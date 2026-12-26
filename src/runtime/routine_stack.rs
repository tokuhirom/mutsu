//! The live routine/block frames, with the one aggregate question the hot
//! path asks kept as a count rather than recomputed by a scan.
//!
//! `running_module_bareword` (`src/vm/vm_var_get_ops.rs`) opens every bareword
//! read with "does any live frame carry a `lexical_package`?", and answered it
//! by walking the whole stack. In a ten-decode `JSON::Fast` profile that
//! function is entered **295,917 times**, and the walk grows with nesting
//! depth on a path that runs per name — `parse-thing` -> `parse-obj` ->
//! `parse-thing` nests as deep as the document does
//! ([#8918](https://github.com/tokuhirom/mutsu/issues/8918)).
//!
//! The count is maintained here rather than at the mutation sites, and that
//! is the whole point of the type existing: `push`/`pop`/`truncate` are
//! spread across nine modules, so a counter kept by hand at each of them goes
//! wrong the first time someone adds a tenth — silently, because nothing
//! would recompute it. With `frames` private, the compiler finds every
//! mutation instead.

//!
//! It also hands out O(1)-amortized immutable snapshots of itself
//! ([`RoutineStack::snapshot`]) for a lazily rendered backtrace: a `die`
//! captures the stack it was thrown from, but only a reader of `.backtrace`
//! pays for rendering it (#9172).

use super::RoutineFrame;
use std::cell::RefCell;
use std::sync::Arc;

pub(crate) use crate::value::frame_fixtures::FrameFixtures;

/// One frame of an immutable stack snapshot, linked to the frame below it.
/// Snapshots taken at different depths share their common prefix.
#[derive(Debug)]
pub(crate) struct FrameNode {
    pub(crate) frame: RoutineFrame,
    pub(crate) parent: Option<Arc<FrameNode>>,
}

impl FrameNode {
    /// The frames of the snapshot ending at `top`, outermost first.
    // Cost: O(s), s = the snapshot's depth.
    pub(crate) fn frames(top: Option<&Arc<FrameNode>>) -> Vec<RoutineFrame> {
        let mut frames = Vec::new();
        let mut node = top;
        while let Some(n) = node {
            frames.push(n.frame);
            node = n.parent.as_ref();
        }
        frames.reverse();
        frames
    }
}

impl Drop for FrameNode {
    /// Unlink iteratively: dropping the last handle on a deep snapshot would
    /// otherwise recurse once per frame.
    fn drop(&mut self) {
        let mut parent = self.parent.take();
        while let Some(node) = parent {
            match Arc::try_unwrap(node) {
                Ok(mut owned) => parent = owned.parent.take(),
                Err(_) => break,
            }
        }
    }
}

/// The interpreter's routine/block frame stack.
#[derive(Debug, Default)]
pub(crate) struct RoutineStack {
    frames: Vec<RoutineFrame>,
    /// How many live frames have `lexical_package.is_some()`.
    ///
    /// Maintained by the three mutators below, which are the only ways the
    /// `Vec` can change — see the module comment.
    lexical_package_frames: usize,
    /// The records of the frames that have one, innermost last. A frame's
    /// [`RoutineFrame::fixtures`] is its entry's index plus one. Like the
    /// count above this lives here so `pop`/`truncate` -- the only ways the
    /// frames change -- cut it back with them and no call site can leave a
    /// record behind its frame.
    fixtures: Vec<FrameFixtures>,
    /// Snapshot nodes for a prefix of `frames`: `nodes[i]` is the node of
    /// `frames[i]`, linked to `nodes[i - 1]`. Built on demand by
    /// [`Self::snapshot`] and cut back by `pop`/`truncate`, so it never runs
    /// past `frames` and a node always describes the live frame at its index
    /// (a frame is never modified in place — there is no `DerefMut`).
    nodes: RefCell<Vec<Arc<FrameNode>>>,
    /// The language revisions a frame's entry replaced, innermost last, as
    /// (frame index, revision to restore) -- see [`Self::enter_revision`].
    revision_saves: Vec<(usize, crate::symbol::Symbol)>,
    /// The `EVAL`s and `do` blocks running on this stack, for backtraces
    /// (#19242, #19244).
    pub(crate) side: super::side_frames::SideFrames,
}

impl RoutineStack {
    /// Whether any live frame carries a `lexical_package`.
    ///
    /// The scan this replaces was `self.routine_stack().iter().rev().any(|f|
    /// f.lexical_package.is_some())`.
    #[inline]
    pub(crate) fn any_lexical_package(&self) -> bool {
        self.lexical_package_frames != 0
    }

    pub(crate) fn push(&mut self, mut frame: RoutineFrame) {
        debug_assert_eq!(frame.fixtures, 0, "a frame with a record goes through push_with_fixtures");
        frame.fixtures_floor = self.fixtures.len() as u32;
        if frame.lexical_package.is_some() {
            self.lexical_package_frames += 1;
        }
        self.frames.push(frame);
        self.enter_revision();
    }

    /// Push a frame together with its fixture record, which the frame then
    /// names through [`RoutineFrame::fixtures`].
    // Cost: O(1) amortized.
    pub(crate) fn push_with_fixtures(&mut self, mut frame: RoutineFrame, fixtures: FrameFixtures) {
        self.fixtures.push(fixtures);
        frame.fixtures = self.fixtures.len() as u32;
        if frame.lexical_package.is_some() {
            self.lexical_package_frames += 1;
        }
        self.frames.push(frame);
        self.enter_revision();
    }

    /// Run a routine declared in a unit of another language revision under
    /// that revision (ADR-17287): while the frame is live the parser's
    /// current revision is the one its declaring file was written for.
    // Cost: O(1) when every loaded unit shares one revision; else one probe.
    #[inline(always)]
    fn enter_revision(&mut self) {
        if crate::parser::unit_revisions::revisions_mixed() {
            self.enter_revision_mixed();
        }
    }

    /// [`Self::enter_revision`] once units of more than one revision are
    /// loaded. Kept out of line so the common check above inlines into every
    /// push as one atomic load.
    #[cold]
    #[inline(never)]
    fn enter_revision_mixed(&mut self) {
        let idx = self.frames.len() - 1;
        let Some(file) = self.frames[idx].def_file else {
            return;
        };
        let Some(wanted) = crate::parser::unit_revisions::unit_language_revision(file) else {
            return;
        };
        let current = crate::symbol::Symbol::intern(&crate::parser::current_language_version());
        if current != wanted {
            self.revision_saves.push((idx, current));
            crate::parser::set_current_language_version(wanted.as_str());
        }
    }

    /// Put back the revisions the frames at index `len` and above replaced.
    // Cost: O(1) when none was replaced.
    #[inline]
    fn leave_revisions(&mut self, len: usize) {
        while let Some(&(idx, previous)) = self.revision_saves.last() {
            if idx < len {
                break;
            }
            crate::parser::set_current_language_version(previous.as_str());
            self.revision_saves.pop();
        }
    }

    /// Give the innermost frame, which has no record, a copy of `fixtures`:
    /// the call of a closure continues its creator's record (ADR-14843).
    // Cost: O(1) amortized.
    pub(crate) fn attach_fixtures_to_top(&mut self, fixtures: FrameFixtures) {
        let Some(top) = self.frames.last_mut() else {
            return;
        };
        if top.fixtures != 0 {
            return;
        }
        self.fixtures.push(fixtures);
        top.fixtures = self.fixtures.len() as u32;
        self.cut_nodes_to(self.frames.len() - 1);
    }

    /// The innermost record, for the scope that pushed it to change.
    // Cost: O(1).
    #[inline]
    pub(crate) fn top_fixtures_mut(&mut self) -> Option<&mut FrameFixtures> {
        self.fixtures.last_mut()
    }

    /// The number of live records, frames' and scoped ones.
    // Cost: O(1).
    #[inline]
    pub(crate) fn fixtures_len(&self) -> usize {
        self.fixtures.len()
    }

    /// Push a record no frame owns: a helper that runs code in a scope that is
    /// no frame of its own (an attribute default, a role body) installs one
    /// for the duration and cuts it back with [`Self::truncate_fixtures`].
    // Cost: O(1) amortized.
    pub(crate) fn push_scoped_fixtures(&mut self, fixtures: FrameFixtures) {
        self.fixtures.push(fixtures);
    }

    /// Cut the records back to `len` (a [`Self::fixtures_len`] taken before
    /// the scoped push).
    // Cost: O(dropped).
    pub(crate) fn truncate_fixtures(&mut self, len: usize) {
        self.fixtures.truncate(len);
    }

    /// The unit-scoped named-sub frame (declared outside every routine and
    /// closure body, see [`RoutineFrame::unit_scoped`]) that is running, when no method record sits
    /// between it and the top of the stack: such a sub does not continue its
    /// CALLER's method record, `self` / `$?CLASS` / `$?ROLE` being lexical to
    /// the declaration, not dynamic (#16099). Block and closure frames (an
    /// `EVAL`'s, an inlined bare block's) continue the enclosing record, so
    /// look through them to the routine that runs them.
    // Cost: O(b), b = the consecutive record-less block frames on top.
    pub(crate) fn plain_sub_frame(&self) -> Option<&RoutineFrame> {
        for f in self.frames.iter().rev() {
            if f.fixtures != 0 || f.is_method {
                return None;
            }
            if !f.is_block {
                return (f.unit_scoped && self.fixtures.len() as u32 <= f.fixtures_floor)
                    .then_some(f);
            }
        }
        None
    }

    /// Whether the running routine owns a fixture record, which is then the
    /// innermost one. An inlined bare block (`method m { { self<k> = 1 } }`)
    /// or `try` body has a frame but no record, and runs in the routine
    /// around it.
    // Cost: O(b), b = the inlined block frames on top.
    #[inline]
    pub(crate) fn running_routine_has_record(&self) -> bool {
        self.frames
            .iter()
            .rev()
            .find(|f| {
                let inlined = f.is_block && (f.is_inlined_block || f.def_file.is_none());
                f.fixtures != 0 || !inlined
            })
            .is_some_and(|f| f.fixtures != 0)
    }

    /// The stack index of the running routine when it is a unit-scoped plain
    /// sub (see [`RoutineFrame::unit_scoped`]), looking through the inlined block
    /// `try` bodies and inlined bare blocks it runs (a called closure ends the search). A routine-local `my sub` registered while the stack was
    /// no deeper than this index belongs to a dynamic caller, not to this
    /// sub's lexical scope (#16099).
    // Cost: O(b), b = the consecutive block frames on top.
    pub(crate) fn unit_scoped_sub_index(&self) -> Option<usize> {
        for (idx, f) in self.frames.iter().enumerate().rev() {
            // A `try` body or an inlined bare block has no declaring file of
            // its own and belongs to the routine around it.
            if f.is_block && (f.is_inlined_block || f.def_file.is_none()) {
                continue;
            }
            // A closure the sub CALLS (`lives-ok { EVAL ... }`) runs in the
            // scope it was created in, which is not the sub's: unknown here.
            if f.is_block {
                return None;
            }
            return (f.unit_scoped && !f.is_method).then_some(idx);
        }
        None
    }

    /// The record of the innermost frame that has one (the fixture rule of
    /// ADR-14633 §2.1).
    // Cost: O(1).
    #[inline]
    pub(crate) fn top_fixtures(&self) -> Option<&FrameFixtures> {
        if self.plain_sub_frame().is_some() {
            return None;
        }
        self.fixtures.last()
    }

    /// Push a copy of a frame that is (or was) on the stack. A frame with a
    /// record gets its own clone of it, so the copy and the original never
    /// name one entry (a `pop` of either would otherwise cut the record of
    /// the other).
    // Cost: O(1) amortized.
    pub(crate) fn push_copy(&mut self, mut frame: RoutineFrame) {
        match frame.fixtures {
            0 => self.push(frame),
            index => {
                let record = self.fixtures[index as usize - 1].clone();
                frame.fixtures = 0;
                self.push_with_fixtures(frame, record);
            }
        }
    }

    /// [`Self::push_copy`] for a frame re-entered on top of deeper frames (a
    /// CATCH handler run at the throw site): a frame with no record of its
    /// own gets a clone of the record that was innermost when it was pushed,
    /// so `self` inside it is its own routine's, not that of a method the
    /// exception came out of.
    // Cost: O(1) amortized.
    pub(crate) fn push_copy_with_visible_record(&mut self, frame: RoutineFrame) {
        let floor = frame.fixtures_floor as usize;
        if frame.fixtures == 0 && floor > 0 && floor < self.fixtures.len() {
            let record = self.fixtures[floor - 1].clone();
            self.push_with_fixtures(frame, record);
        } else {
            self.push_copy(frame);
        }
    }

    /// Replace the innermost frame in place, keeping its fixture record. The
    /// replacement names the same record, so it may change any other field.
    // Cost: O(1).
    pub(crate) fn replace_top(&mut self, frame: RoutineFrame) {
        if let Some(top) = self.frames.last_mut() {
            debug_assert_eq!(top.fixtures, frame.fixtures);
            match (top.lexical_package.is_some(), frame.lexical_package.is_some()) {
                (true, false) => self.lexical_package_frames -= 1,
                (false, true) => self.lexical_package_frames += 1,
                _ => {}
            }
            *top = frame;
            self.cut_nodes_to(self.frames.len() - 1);
        }
    }

    /// Let the top frame go on as invocation `id`, and answer the id it had:
    /// a frame rebuilt from a parked one.
    // Cost: O(1).
    pub(crate) fn resume_top_as(&mut self, id: u64) -> Option<u64> {
        let top = self.frames.last_mut()?;
        Some(std::mem::replace(&mut top.invocation_id, id))
    }

    pub(crate) fn pop(&mut self) -> Option<RoutineFrame> {
        let frame = *self.frames.last()?;
        self.pop_discard();
        Some(frame)
    }

    /// [`Self::pop`] for a caller that does not want the frame back: every
    /// routine return. Reads the two fields it needs in place instead of
    /// moving the whole frame out.
    // Cost: O(1) unless snapshot nodes or revision saves are being cut.
    #[inline]
    pub(crate) fn pop_discard(&mut self) {
        let Some(frame) = self.frames.last() else {
            return;
        };
        let fixtures = frame.fixtures;
        let had_lexical_package = frame.lexical_package.is_some();
        let len = self.frames.len() - 1;
        self.frames.truncate(len);
        if !self.revision_saves.is_empty() {
            self.leave_revisions(len);
        }
        if fixtures != 0 {
            self.fixtures.truncate(fixtures as usize - 1);
        }
        self.cut_nodes();
        if had_lexical_package {
            self.lexical_package_frames -= 1;
        }
    }

    /// Drop every frame above `len`.
    ///
    /// Counting the dropped tail is `O(dropped)`, not `O(depth)`: the frames
    /// being removed are exactly the ones whose contribution has to go.
    pub(crate) fn truncate(&mut self, len: usize) {
        if len >= self.frames.len() {
            return;
        }
        let dropped = self.frames[len..]
            .iter()
            .filter(|f| f.lexical_package.is_some())
            .count();
        self.lexical_package_frames -= dropped;
        // The dropped frames' records start at the first dropped frame that
        // has one.
        if let Some(first) = self.frames[len..].iter().find(|f| f.fixtures != 0) {
            self.fixtures.truncate(first.fixtures as usize - 1);
        }
        self.frames.truncate(len);
        self.leave_revisions(len);
        self.cut_nodes();
    }

    /// Drop the snapshot nodes of frames that are no longer live.
    #[inline]
    fn cut_nodes(&mut self) {
        self.cut_nodes_to(self.frames.len());
    }

    #[inline]
    fn cut_nodes_to(&mut self, len: usize) {
        let nodes = self.nodes.get_mut();
        if nodes.len() > len {
            nodes.truncate(len);
        }
    }

    /// Set [`RoutineFrame::value_only_result`] on the frame just pushed. The
    /// one in-place change a frame takes: it is made before any code runs in
    /// the frame, so no snapshot node describes the frame yet (snapshots are
    /// built lazily, for frames already on the stack when one is taken).
    // Cost: O(1).
    pub(crate) fn mark_top_value_only_result(&mut self) {
        debug_assert!(
            self.nodes.borrow().len() < self.frames.len(),
            "a snapshot already describes the frame being marked"
        );
        if let Some(frame) = self.frames.last_mut() {
            frame.value_only_result = true;
        }
    }

    /// Set how a backtrace names the frame just pushed. As for
    /// [`Self::mark_top_value_only_result`], no snapshot node describes it yet.
    // Cost: O(1).
    pub(crate) fn show_top_as(&mut self, display: mutsu_core::routine_frame::FrameDisplay) {
        debug_assert!(
            self.nodes.borrow().len() < self.frames.len(),
            "a snapshot already describes the frame being marked"
        );
        if let Some(frame) = self.frames.last_mut() {
            frame.display = display;
        }
    }

    /// An immutable snapshot of the live frames, as the innermost frame's
    /// node (`None` for an empty stack).
    ///
    /// Only the frames pushed since the last snapshot get a node: the prefix
    /// already built is shared, so each frame is copied at most once per
    /// lifetime and the cost is charged to its push.
    ///
    /// `callable_id` answers the id that the copy of a frame records.
    // Cost: O(1) amortized (O(k), k = frames pushed since the last snapshot
    // that are still live).
    pub(crate) fn snapshot(
        &self,
        callable_id: impl Fn(&RoutineFrame) -> u64,
    ) -> Option<Arc<FrameNode>> {
        let mut nodes = self.nodes.borrow_mut();
        for frame in &self.frames[nodes.len()..] {
            let node = Arc::new(FrameNode {
                frame: RoutineFrame {
                    callable_id: callable_id(frame),
                    ..*frame
                },
                parent: nodes.last().cloned(),
            });
            nodes.push(node);
        }
        nodes.last().cloned()
    }
}

impl std::ops::Deref for RoutineStack {
    type Target = Vec<RoutineFrame>;

    /// Read-only access to the frames: `len`, `is_empty`, `last`, `iter`,
    /// indexing. Deliberately NOT `DerefMut` — a `&mut Vec` would hand out
    /// `push`/`pop`/`truncate` again, past the count.
    fn deref(&self) -> &Vec<RoutineFrame> {
        &self.frames
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::symbol::Symbol;
    use crate::value::Value;

    fn class_of(stack: &RoutineStack) -> String {
        match stack.top_fixtures().unwrap().class.as_ref().unwrap().view() {
            crate::value::ValueView::Package(p) => p.as_str().to_string(),
            other => panic!("not a package: {other:?}"),
        }
    }

    fn frame(lexical: bool) -> RoutineFrame {
        RoutineFrame {
            package: crate::sym!("GLOBAL"),
            lexical_package: lexical.then(|| crate::sym!("M")),
            name: crate::sym!("f"),
            line: None,
            file: None,
            is_method: false,
            is_submethod: false,
            is_block: false,
            is_inlined_block: false,
            is_hidden_from_backtrace: false,
            def_file: None,
            invocation_id: 0,
            callable_id: 0,
            outer_id: 0,
            code: 0,
            fixtures: 0,
            unit_scoped: false,
            fixtures_floor: 0,
            value_only_result: false,
            display: Default::default(),
        }
    }

    /// The count must equal what the scan it replaces would answer, after
    /// every mutation — that equivalence is the only reason the fast answer
    /// is allowed to exist.
    fn assert_agrees(stack: &RoutineStack) {
        let by_scan = stack.iter().any(|f| f.lexical_package.is_some());
        assert_eq!(stack.any_lexical_package(), by_scan);
        let counted = stack.iter().filter(|f| f.lexical_package.is_some()).count();
        assert_eq!(stack.lexical_package_frames, counted);
    }

    /// A record-less block frame: continues the enclosing record.
    fn block() -> RoutineFrame {
        RoutineFrame {
            is_block: true,
            ..frame(false)
        }
    }

    fn named(name: &str) -> RoutineFrame {
        RoutineFrame {
            name: Symbol::intern(name),
            ..frame(false)
        }
    }

    fn names(top: Option<&Arc<FrameNode>>) -> Vec<String> {
        FrameNode::frames(top)
            .iter()
            .map(|f| f.name.resolve())
            .collect()
    }

    #[test]
    fn a_snapshot_is_the_stack_it_was_taken_from() {
        let mut stack = RoutineStack::default();
        assert!(stack.snapshot(|f| f.callable_id).is_none());
        stack.push(named("a"));
        stack.push(named("b"));
        let first = stack.snapshot(|f| f.callable_id);
        assert_eq!(names(first.as_ref()), ["a", "b"]);
        // Popping and pushing a different frame must not leak the old node.
        stack.pop();
        stack.push(named("c"));
        stack.push(named("d"));
        let second = stack.snapshot(|f| f.callable_id);
        assert_eq!(names(second.as_ref()), ["a", "c", "d"]);
        // The earlier snapshot is immutable.
        assert_eq!(names(first.as_ref()), ["a", "b"]);
        // The shared prefix is one node.
        let a_of = |top: &Option<Arc<FrameNode>>| {
            let mut n = top.clone().unwrap();
            while let Some(p) = n.parent.clone() {
                n = p;
            }
            n
        };
        assert!(Arc::ptr_eq(&a_of(&first), &a_of(&second)));
        stack.truncate(1);
        stack.push(named("e"));
        assert_eq!(names(stack.snapshot(|f| f.callable_id).as_ref()), ["a", "e"]);
        stack.truncate(0);
        assert!(stack.snapshot(|f| f.callable_id).is_none());
    }

    #[test]
    fn dropping_a_deep_snapshot_does_not_recurse() {
        let mut stack = RoutineStack::default();
        for _ in 0..200_000 {
            stack.push(frame(false));
        }
        let snap = stack.snapshot(|f| f.callable_id);
        stack.truncate(0);
        drop(snap);
    }

    #[test]
    fn the_count_tracks_push_and_pop() {
        let mut stack = RoutineStack::default();
        assert_agrees(&stack);
        for lexical in [false, true, false, true, true] {
            stack.push(frame(lexical));
            assert_agrees(&stack);
        }
        assert!(stack.any_lexical_package());
        while stack.pop().is_some() {
            assert_agrees(&stack);
        }
        assert!(!stack.any_lexical_package());
    }

    #[test]
    fn the_count_tracks_truncate_including_the_no_op_cases() {
        let mut stack = RoutineStack::default();
        for lexical in [true, false, true, false, true] {
            stack.push(frame(lexical));
        }
        // A `len` at or above the current depth removes nothing.
        stack.truncate(5);
        assert_eq!(stack.len(), 5);
        assert_agrees(&stack);
        stack.truncate(9);
        assert_eq!(stack.len(), 5);
        assert_agrees(&stack);
        // Dropping the tail drops exactly the tail's contribution.
        stack.truncate(2);
        assert_eq!(stack.len(), 2);
        assert_agrees(&stack);
        assert!(stack.any_lexical_package());
        stack.truncate(1);
        assert_agrees(&stack);
        assert!(stack.any_lexical_package());
        stack.truncate(0);
        assert_agrees(&stack);
        assert!(!stack.any_lexical_package());
        // ...and an empty stack truncates without underflowing.
        stack.truncate(0);
        assert_agrees(&stack);
    }

    fn fixtures(class: &str) -> FrameFixtures {
        FrameFixtures {
            invocant: Some(Value::int(1)),
            class: Some(Value::package(Symbol::intern(class))),
            role: None,
        }
    }

    #[test]
    fn a_plain_sub_frame_does_not_continue_its_callers_record() {
        let mut stack = RoutineStack::default();
        stack.push_with_fixtures(frame(false), fixtures("A"));
        // A block between the method and the top still sees the record...
        stack.push(block());
        assert_eq!(class_of(&stack), "A");
        // ...a sub declared outside every routine and called from the method
        // does not, nor does a block the sub runs.
        let unit_sub = RoutineFrame {
            unit_scoped: true,
            ..frame(false)
        };
        stack.push(unit_sub);
        assert!(stack.top_fixtures().is_none());
        stack.push(block());
        assert!(stack.top_fixtures().is_none());
        stack.pop();
        stack.pop();
        assert_eq!(class_of(&stack), "A");
        // A sub declared inside a routine may see that routine's record.
        stack.push(frame(false));
        assert_eq!(class_of(&stack), "A");
    }

    #[test]
    fn records_are_cut_back_with_their_frames() {
        let mut stack = RoutineStack::default();
        assert!(stack.top_fixtures().is_none());
        stack.push_with_fixtures(frame(false), fixtures("A"));
        stack.push(block());
        stack.push_with_fixtures(frame(false), fixtures("B"));
        assert_eq!(class_of(&stack), "B");
        // A block frame without a record leaves the innermost record answering.
        stack.push(block());
        assert_eq!(class_of(&stack), "B");
        stack.pop();
        stack.pop();
        assert_eq!(class_of(&stack), "A");
        // replace_top keeps the record of the frame it replaces.
        let top = *stack.last().unwrap();
        stack.replace_top(RoutineFrame { callable_id: 7, ..top });
        assert_eq!(stack.last().unwrap().callable_id, 7);
        assert_eq!(class_of(&stack), "A");
        // truncate drops the records of every dropped frame.
        stack.push_with_fixtures(frame(false), fixtures("C"));
        stack.push_with_fixtures(frame(false), fixtures("D"));
        stack.truncate(1);
        assert_eq!(class_of(&stack), "A");
        stack.truncate(0);
        assert!(stack.top_fixtures().is_none());
    }

    #[test]
    fn a_copied_frame_owns_a_clone_of_the_record() {
        let mut stack = RoutineStack::default();
        stack.push_with_fixtures(frame(false), fixtures("A"));
        stack.push(block());
        let original = stack.iter().next().copied().unwrap();
        stack.push_copy(original);
        assert_eq!(class_of(&stack), "A");
        // Popping the copy leaves the original's record in place.
        stack.pop();
        assert_eq!(class_of(&stack), "A");
        stack.pop();
        stack.pop();
        assert!(stack.top_fixtures().is_none());
    }

    #[test]
    fn replace_top_tracks_the_lexical_package_count() {
        let mut stack = RoutineStack::default();
        stack.push(frame(false));
        stack.replace_top(frame(true));
        assert_agrees(&stack);
        assert!(stack.any_lexical_package());
        stack.replace_top(frame(false));
        assert_agrees(&stack);
        assert!(!stack.any_lexical_package());
    }
}
