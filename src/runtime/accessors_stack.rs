//! Routine / block / gather execution-stack accessors and current-package state.
use crate::runtime::async_state::{GatherCollector, GatherPuller};
use super::*;

use mutsu_core::routine_frame::{ExitTarget, FrameDisplay};

/// How many values past its limit a pull lets the code of a phaser or a
/// handler `take` before it stops it in the middle.
const HANDLER_TAKE_OVERSHOOT: usize = 4096;

/// What a pushed block frame stands for.
#[derive(Clone, Copy)]
enum BlockFrame {
    /// A statement-level block compiled in place.
    Inlined,
    /// A called block: its own id, and that of the callable around it.
    Called { id: u64, outer_id: u64 },
    /// The expression of a `WhateverCode`.
    Thunk,
    /// Any other.
    Plain,
}

impl Interpreter {
    /// Announce that something a name-keyed dispatch cache depends on changed,
    /// **other than** the registry's functions map itself — a routine was
    /// wrapped or unwrapped, a lexical import scope popped, a proto marker
    /// moved, an `our`-scoped alias was installed.
    ///
    /// Such a change leaves no trace in `Registry::functions`, so the map's
    /// version stamp (see `runtime::function_table`) cannot retire the affected
    /// answers and this call has to drop them outright. That is why it is the
    /// expensive form: every generation-tagged memo is emptied, not just the
    /// entries for one name, and the base-name key index goes with it.
    ///
    /// **Prefer [`Self::invalidate_fn_resolution_for_keys`]** for the ordinary
    /// case of "I inserted or removed these registry keys". That form keeps
    /// every memo whose generation the map itself will retire, which is what
    /// makes a per-call `my sub` re-registration affordable
    /// ([#8314](https://github.com/tokuhirom/mutsu/issues/8314)).
    ///
    /// `MUTSU_VM_STATS=1`'s `fn-resolve-gen-bumps` line attributes every
    /// generation *change* to its source location, so a new one is visible.
    #[track_caller]
    /// Drop this thread's routine-resolution memos when the shared `.wrap`
    /// tables moved since they were filled -- by a wrap on any thread
    /// (ADR-17216 §2.3). Called at the entry of the named call ops, whose
    /// name-keyed caches do not consult the wrap tables on a hit.
    // Cost: O(1), one atomic load, unless the tables moved.
    #[inline]
    pub(crate) fn sync_world_wraps(&mut self) {
        let generation = self.dispatch.wraps.generation();
        if generation != self.caches.wraps_gen_seen {
            self.caches.wraps_gen_seen = generation;
            // A wrap moves no registry key, so the base-name key index stays.
            self.invalidate_fn_resolution_changing_keys(std::iter::empty());
        }
    }

    pub(crate) fn invalidate_fn_resolution(&mut self) {
        self.caches.clear_fn_resolution_memos();
        crate::vm::vm_stats::record_fn_keys_base_invalidation(self.dispatch.fn_keys_by_base.len());
        self.dispatch.clear_fn_keys_index();
        self.renew_fn_resolution_version();
    }

    /// [`Self::invalidate_fn_resolution`] for a caller that knows every
    /// registry key whose presence it changed (an import scope's pop names the
    /// keys its rollback removed or put back): every memo goes as there, but
    /// the base-name key index keeps its entries for the other names, so the
    /// next lookup does not rescan the whole registry (#9170).
    // Cost: O(c + k), c = cached resolutions dropped, k = `keys`.
    #[track_caller]
    pub(crate) fn invalidate_fn_resolution_changing_keys(
        &mut self,
        keys: impl IntoIterator<Item = Symbol>,
    ) {
        self.caches.clear_fn_resolution_memos();
        let mut evicted = 0usize;
        for key in keys {
            if self.dispatch.evict_fn_keys_base(key) {
                evicted += 1;
            }
        }
        crate::vm::vm_stats::record_fn_keys_base_invalidation(evicted);
        self.renew_fn_resolution_version();
    }


    #[track_caller]
    fn renew_fn_resolution_version(&mut self) {
        // ...and give the map a version it has never had, so that the caches
        // which self-refresh off the generation rather than being cleared here
        // -- the ADR-0066 callsite inline-cache epoch -- see the change too. Mirroring the unchanged version instead left a
        // `&wrapped.wrap(...)` invisible to a call site that had already run
        // (`t/routines/call/call-inline-cache.t` test 6): nothing about the
        // functions map moved, so nothing retired the resolution those caches
        // were holding. Keeping `fn_resolve_gen == functions_version()` as a
        // whole-program invariant is also what makes the mirror easy to reason
        // about: there is exactly one name for "which map is installed".
        self.types.routines_mut().renew_functions_version();
        self.sync_fn_resolve_gen();
    }

    /// [`Self::invalidate_fn_resolution`] for the ordinary case: the caller
    /// wrote `Registry::functions` and knows exactly which registry keys it
    /// inserted or removed.
    ///
    /// Nothing is cleared wholesale here. The map stamped itself with a fresh
    /// version when the caller wrote it, so every memo tagged with the previous
    /// version is retired by that stamp alone — and, crucially, becomes live
    /// again if the map is later restored to the state it named. Entering
    /// `unjsonify-string` installs `JSON::Fast::fetch-codepoint` and leaving it
    /// removes that one key again, so the steady-state map is back after every
    /// call; the memos describing it now survive the round trip instead of
    /// being rebuilt from a full registry scan on the far side.
    ///
    /// The keys are still needed for `fn_keys_by_base`, which is a per-base-name
    /// index rather than a generation-tagged memo: only the base names the
    /// change actually touched are evicted.
    ///
    /// Passing a key that did NOT change is harmless (a spurious eviction);
    /// MISSING one that did is a stale index, which the debug-only audit in
    /// [`Self::fn_base_name_registered`] turns into a located panic on the next
    /// resolution rather than a silent mis-dispatch.
    #[track_caller]
    pub(crate) fn invalidate_fn_resolution_for_keys(
        &mut self,
        keys: impl IntoIterator<Item = Symbol>,
    ) {
        let mut evicted = 0usize;
        for key in keys {
            if self.dispatch.evict_fn_keys_base(key) {
                evicted += 1;
            }
        }
        crate::vm::vm_stats::record_fn_keys_base_invalidation(evicted);
        self.sync_fn_resolve_gen();
    }

    /// Re-read `fn_resolve_gen` from the functions map's own version stamp.
    ///
    /// `fn_resolve_gen` is a mirror of `Registry::functions_version()`, not a
    /// counter of its own: the map names its content and this field just
    /// carries that name to the memo read sites, which cannot take a registry
    /// guard on every probe. Mirroring rather than incrementing is what lets a
    /// generation *recur* -- a scope restore reinstalls the very `Arc` the
    /// snapshot took, version included, so the value here goes back to what it
    /// was before the excursion and the memos from before it are valid again.
    ///
    /// A call that finds the version unmoved is a no-op, which quietly absorbs
    /// the several places that announce one registry write twice (the
    /// `RegisterSub` opcode invalidates after `register_compiled_sub_decl`,
    /// which already invalidated on whichever install path it took).
    #[track_caller]
    pub(crate) fn sync_fn_resolve_gen(&mut self) {
        let version = self.types.routines().functions_version();
        if self.caches.fn_resolve_gen == version {
            return;
        }
        self.caches.fn_resolve_gen = version;
        crate::vm::vm_stats::record_fn_resolve_gen_bump(std::panic::Location::caller());
    }

    pub(crate) fn routine_stack_top(&self) -> Option<&super::RoutineFrame> {
        self.routine_stack.last()
    }

    pub(crate) fn routine_stack(&self) -> &[super::RoutineFrame] {
        &self.routine_stack
    }

    /// The side-frame records of the routine stack (see
    /// [`super::side_frames`]).
    // Cost: O(1).
    pub(crate) fn routine_stack_side_mut(&mut self) -> &mut super::side_frames::SideFrames {
        &mut self.routine_stack.side
    }

    /// The `EVAL`s and `do` blocks running on the routine stack, outermost
    /// first (#19242, #19244).
    // Cost: O(f), f = running EVALs and `do` blocks.
    pub(crate) fn running_side_frames(&self) -> Vec<super::side_frames::SideFrame> {
        self.routine_stack.side.within(self.routine_stack.len())
    }

    /// An immutable snapshot of the routine stack (see
    /// [`super::routine_stack::RoutineStack::snapshot`]).
    // Cost: O(1) amortized.
    pub(crate) fn routine_stack_snapshot(
        &self,
    ) -> Option<std::sync::Arc<super::routine_stack::FrameNode>> {
        // A routine's frame is found by the id its blocks captured.
        self.routine_stack.snapshot(|frame| match frame.callable_id {
            0 if !frame.is_block => self
                .registration_clone_id(frame.package.as_str(), frame.name.as_str())
                .unwrap_or(0),
            id => id,
        })
    }

    /// Package that owns the lexical context of a private-method call.
    ///
    /// A top-level sub declared in a `unit class` runs with a `GLOBAL` runtime
    /// package for historical module-loading reasons, but its routine frame
    /// still records the unit class as `lexical_package`. That lexical owner
    /// must win over an enclosing method's dispatch class: an exported
    /// operator sub in `Number` can call ` $value!native-int ` even when the
    /// operator was invoked from a different class's method.
    ///
    /// A closure's frame names the package it was WRITTEN in, and that wins
    /// over whichever method happens to be running it: a `Proxy` FETCH
    /// `method () { $SELF!state }` declared in a role keeps its access to the
    /// role's private methods when some other class's `ACCEPTS` reads the
    /// Proxy (Tinky's `State.ACCEPTS(Object)`). That holds whether the closure
    /// is a block or an anonymous routine.
    pub(crate) fn private_calling_package(&self) -> Option<String> {
        let is_type = |package: &Symbol| {
            let package = package.as_str();
            self.types.registry().classes.contains_key(package)
                || self.types.registry().roles.contains_key(package)
        };
        if let Some(frame) = self.types.method_class_stack.last()
            && frame.authorizes_private
        {
            return Some(frame.name.resolve());
        }
        if let Some(frame) = self.routine_stack.last() {
            if let Some(package) = frame.lexical_package.filter(is_type) {
                return Some(package.resolve());
            }
            // An anonymous routine (`method () { ... }` held in a value and
            // called through it) is a closure too: no by-name dispatch pushed
            // a `method_class_stack` entry for it, so the class below would be
            // whichever method happens to be calling it.
            let anonymous =
                frame.name.is_empty() || frame.name == crate::symbol::wk::anon_routine();
            if (frame.is_block || anonymous) && is_type(&frame.package) {
                return Some(frame.package.resolve());
            }
        }
        self.types
            .method_class_stack
            .last()
            .map(|f| f.name.resolve())
            .or_else(|| Some(self.current_package().to_string()))
    }

    /// Whether any live frame carries a `lexical_package`.
    ///
    /// A count maintained by [`crate::runtime::routine_stack::RoutineStack`],
    /// not a walk of it: two gates ask this per NAME — the bareword read in
    /// `running_module_bareword` and the module-table preference in
    /// `get_env_with_main_alias_inner` — and the walk they used grew with
    /// nesting depth (#8918).
    pub(crate) fn any_lexical_package_frame(&self) -> bool {
        self.routine_stack.any_lexical_package()
    }

    /// Whether an actual **routine** (sub/method) encloses the running code —
    /// not merely some frame. A bare `{ ... }` block, a `for` body and a
    /// closure all push a `RoutineFrame` with `is_block: true`, so
    /// `!routine_stack.is_empty()` answers "is any frame live", which is a
    /// different question.
    ///
    /// It matters for `return`: a `return` in a non-routine block does a
    /// *non-local* return when a routine lexically encloses it, and throws
    /// `X::ControlFlow::Return` when none does. Deciding that from
    /// `is_empty()` made an `EVAL` run inside a mainline `{ ... }` block
    /// compile its snippet as "inside a routine", so a `return` in the
    /// snippet's own pointy block returned from whatever sub later called it
    /// instead of throwing (`roast/S04-statements/return.t` test 15).
    pub(crate) fn enclosing_routine_exists(&self) -> bool {
        self.routine_stack.iter().any(|f| !f.is_block)
    }

    /// Whether a `return`'s captured `return_target` still names
    /// a routine frame actually on the dynamic call stack right now — the
    /// general, "right at the return site" liveness check `EvalContextRoutineState`
    /// (`classify_eval_context_routine`, ADR-0037 §2.3) already applies for an
    /// `EVAL ..., context => $ctx` unit, generalized here for an ordinary
    /// (non-EVAL) closure's captured `return`.
    ///
    /// A `return` inside a closure lexically written inside routine `R`
    /// always compiles to propagate a `CX::Return` signal (the compiler
    /// cannot know at compile time whether `R`'s call frame will still be
    /// live when the closure is eventually invoked — that is a dynamic
    /// question). Every routine-call boundary the signal passes through
    /// (`vm_call_named_inner.rs`, `vm_closure_dispatch.rs`) checks "is this
    /// frame the target" and keeps propagating on a miss — correct as far as
    /// it goes, but it never asks "could ANY live frame still be the
    /// target", so a signal whose target already exited keeps propagating
    /// uncaught straight through every `try`/`CATCH` boundary along the way,
    /// instead of being caught by the nearest one (raku: the nearest
    /// enclosing `CATCH` sees a real `X::ControlFlow::Return`).
    ///
    /// This walks every live (non-block) routine frame and resolves its
    /// CURRENT registration id via `registration_clone_id` — the same id
    /// space `RuntimeError::return_target` and `SubData::id`
    /// live in (see that field's doc comment) — so it answers precisely
    /// "does `target_id` still belong to something on the stack", not just
    /// "is the stack non-empty" (which `enclosing_routine_exists` answers,
    /// too coarse here: an unrelated routine frame, e.g. a `subtest`
    /// wrapper, does not make a DIFFERENT routine's captured return live).
    pub(crate) fn return_target_is_live(&self, target: ExitTarget) -> bool {
        self.routine_stack
            .iter()
            .any(|f| !f.is_block && self.frame_is_target(f, target))
    }

    /// Whether the routine frame `frame` is the activation `target` names.
    // Cost: O(1) plus one registration-id lookup.
    fn frame_is_target(&self, frame: &RoutineFrame, target: ExitTarget) -> bool {
        (frame.callable_id != 0 && target.names(Some(frame.callable_id), frame.invocation_id))
            || target.names(
                self.registration_clone_id(frame.package.as_str(), frame.name.as_str()),
                frame.invocation_id,
            )
    }

    /// Whether `err` is a non-local `return` that is merely passing through
    /// the innermost routine frame: it is stamped with the routine it leaves
    /// and that routine is not the one running. The passed-through frame exits
    /// by unwinding, so its KEEP/UNDO phasers see an unsuccessful exit (UNDO)
    /// whatever value the `return` carries.
    // Cost: O(1) plus one registration-id lookup.
    pub(crate) fn return_passes_through_innermost_routine(&self, err: &RuntimeError) -> bool {
        let Some(target) = err.return_target() else {
            return false;
        };
        if err.return_value.is_none() {
            return false;
        }
        match self.routine_stack.iter().rev().find(|f| !f.is_block) {
            Some(frame) => !self.frame_is_target(frame, target),
            None => false,
        }
    }

    /// Mark the innermost routine frame `is hidden-from-backtrace`.
    // Cost: O(1).
    pub(crate) fn hide_top_routine_from_backtrace(&mut self) {
        if let Some(mut frame) = self.routine_stack.last().copied() {
            frame.is_hidden_from_backtrace = true;
            self.routine_stack.replace_top(frame);
        }
    }

    /// Stamp `id` on the innermost routine frame, for a routine that has no
    /// registry entry to resolve its id from (an anonymous `sub`).
    // Cost: O(1).
    pub(crate) fn set_top_routine_callable_id(&mut self, id: u64) {
        // A pushed frame is never modified in place (the stack caches
        // snapshot nodes over it), so replace it.
        if let Some(mut frame) = self.routine_stack.last().copied() {
            frame.callable_id = id;
            self.routine_stack.replace_top(frame);
        }
    }

    /// Push a new routine frame. `line` and `file` record the call-site
    /// in the *caller* (the line/file where this function was called from);
    /// `def_file` is the file the routine's body lives in (None = main
    /// script), used by backtrace rendering.
    ///
    /// Takes `Symbol`s (`RoutineFrame`'s fields are all interned) so the push
    /// itself never allocates; a caller holding only a `&str`/`String` should
    /// intern via `Symbol::intern` (a thread-local cache hit after the first
    /// call for a given call site, since the same name/package is reused on
    /// every repeat call).
    ///
    /// `name` is stripped of any `Pkg::` qualification before it is stored.
    /// A qualified callsite (`P::f()`) hands every call path here whatever
    /// text named the routine at the callsite -- some (the general dispatch
    /// entry) already resolve that back down to the routine's own short
    /// name first, others (the light-call fast paths, which push their own
    /// frame directly) do not, so a qualified call could reach this point
    /// carrying `P::f` as its OWN name. The qualification belongs on
    /// `package` alone: `resolve_code_var`'s `?ROUTINE` arm reads this
    /// frame's `name` straight into `&?ROUTINE.name`, so an unstripped
    /// qualification leaked there directly, and repeat calls (served by the
    /// light-call caches, which push their frame without going through the
    /// general entry at all) kept leaking it even once the general entry's
    /// own call was fixed to resolve the short name first (#8347).
    pub(crate) fn push_routine_with_location(
        &mut self,
        package: Symbol,
        name: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
        def_file: Option<Symbol>,
    ) {
        self.push_routine_with_visibility(package, name, line, file, def_file, false, 0, false);
    }

    /// A routine's `$_` is its own: a typed `$_` the *caller* declared (a
    /// `Foo $_` parameter) is not a constraint on the callee's topic, so the
    /// scoped constraint entry the callee's env inherited is dropped on entry.
    /// A `$_` parameter of the callee itself binds after this and re-registers.
    // Cost: O(1); a single bit test unless a typed `$_` was ever declared.
    pub(super) fn drop_inherited_topic_constraint(&mut self) {
        // Interned once: this runs on every routine entry, and the intern
        // budget per call (`tests/routine_package_switch_budget.rs`) is ~0.
        static TOPIC: std::sync::LazyLock<Symbol> = std::sync::LazyLock::new(|| crate::sym!("_"));
        let topic = *TOPIC;
        if crate::runtime::runtime_var_meta::env_type_constraint_seen_for(topic) {
            self.env.remove_sym(crate::runtime::runtime_var_meta::type_meta_key_for_sym(topic));
        }
    }

    /// Drop the type record of `$_` for a scope with a topic of its own, and
    /// answer it for [`Self::put_topic_constraint`].
    // Cost: O(1) unless a typed `$_` was ever declared; then O(d), d = the
    // env's tiers.
    pub(super) fn take_topic_constraint(&mut self) -> Option<Value> {
        let topic = crate::symbol::wk::topic();
        if !crate::runtime::runtime_var_meta::env_type_constraint_seen_for(topic) {
            return None;
        }
        let key = crate::runtime::runtime_var_meta::type_meta_key_for_sym(topic);
        let record = self.env.get_sym(key).cloned()?;
        self.env.remove_sym(key);
        Some(record)
    }

    /// Give `$_` back the type record [`Self::take_topic_constraint`] took.
    // Cost: O(1).
    pub(super) fn put_topic_constraint(&mut self, record: Value) {
        let topic = crate::symbol::wk::topic();
        self.env.insert_sym(
            crate::runtime::runtime_var_meta::type_meta_key_for_sym(topic),
            record,
        );
    }

    /// Have a backtrace name the frame just pushed after `kind`, the routine
    /// value's own `__mutsu_callable_type`.
    // Cost: O(1).
    pub(crate) fn show_top_routine_as_declared(&mut self, kind: &Value) {
        let display = match kind.view() {
            ValueView::Str(kind) if kind.as_str() == "Method" => FrameDisplay::Method,
            ValueView::Str(kind) if kind.as_str() == "Submethod" => FrameDisplay::Submethod,
            _ => return,
        };
        self.routine_stack.show_top_as(display);
    }

    /// Push the frame of a `token`, `rule` or `regex`.
    // Cost: as `push_routine_with_visibility`.
    pub(crate) fn push_regex_routine(
        &mut self,
        package: Symbol,
        name: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
        def_file: Option<Symbol>,
    ) {
        self.push_routine_with_location(package, name, line, file, def_file);
        self.routine_stack.show_top_as(FrameDisplay::Regex);
    }

    /// Push a routine frame with its declaration's backtrace visibility and
    /// the address of its body (`RoutineFrame::code`, `0` = not recorded).
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn push_routine_with_visibility(
        &mut self,
        package: Symbol,
        name: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
        def_file: Option<Symbol>,
        is_hidden_from_backtrace: bool,
        code: usize,
        unit_scoped: bool,
    ) {
        self.drop_inherited_topic_constraint();
        let invocation_id = self.async_state.take_invocation_id();
        let lexical_package = self.lexical_package_for_frame(def_file);
        // Decided once per symbol (`src/qualified.rs`): this runs on every
        // routine call, and the `rsplit_once("::")` it replaces built a
        // `StrSearcher` each time, qualified or not.
        let name = if crate::qualified::is_qualified(name) {
            crate::qualified::unqualified_part(name)
        } else {
            name
        };
        let frame = super::RoutineFrame {
            package,
            lexical_package,
            name,
            line,
            file,
            is_method: false,
            is_submethod: false,
            is_block: false,
            is_inlined_block: false,
            is_hidden_from_backtrace,
            def_file,
            invocation_id,
            callable_id: 0,
            outer_id: 0,
            code,
            fixtures: 0,
            unit_scoped,
            fixtures_floor: 0,
            value_only_result: false,
            display: Default::default(),
        };
        self.record_profile_routine_frame(&frame);
        self.routine_stack.push(frame);
    }

    /// Mark the frame just pushed as one whose call site reads the result
    /// only for its value ([`RoutineFrame::value_only_result`], #20099).
    // Cost: O(1).
    pub(crate) fn mark_top_frame_value_only_result(&mut self) {
        self.routine_stack.mark_top_value_only_result();
    }

    /// Push a block/closure routine frame. `def_file` is the file the block's
    /// body was written in, known when the frame comes from a closure value
    /// (`SubData::source_file`); an inlined bare block passes `None` and is
    /// attributed to the routine that lexically encloses it.
    // Cost: O(1) amortized.
    pub(crate) fn push_block_routine_with_location(
        &mut self,
        package: Symbol,
        name: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
        def_file: Option<Symbol>,
    ) {
        self.push_block_frame(package, name, line, file, def_file, BlockFrame::Plain);
    }

    /// [`Self::push_block_routine_with_location`] for a call of the block
    /// `data`, which a backtrace names by the code around it. The frame of a
    /// `WhateverCode` records nothing: a backtrace leaves it out.
    // Cost: O(1) amortized.
    pub(crate) fn push_called_block_frame(
        &mut self,
        data: &crate::value::SubData,
        name: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
        is_whatever_code: bool,
    ) {
        let kind = if is_whatever_code {
            BlockFrame::Thunk
        } else {
            BlockFrame::Called {
                id: data.id,
                outer_id: data.env.callable_id().unwrap_or(0) as u64,
            }
        };
        let def_file = data.source_file;
        self.push_block_frame(data.package, name, line, file, def_file, kind);
    }

    /// Push the frame of an inlined bare block -- a statement-level `{ ... }`
    /// run in place rather than called. It is anonymous and belongs to the
    /// routine that lexically encloses it (#10786).
    // Cost: O(1) amortized.
    pub(crate) fn push_inlined_block_frame(
        &mut self,
        package: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
    ) {
        self.push_block_frame(package, crate::sym!(""), line, file, None, BlockFrame::Inlined);
    }

    /// Push the frame a `gather` body runs under when it is pulled: a block
    /// frame (not inlined: the compunit lookups skip inlined ones) that names the file the `gather` was written in, so names
    /// resolved through the running frame's compunit (a constant its module
    /// `use`d) are the defining unit's, not the puller's.
    // Cost: O(1) amortized.
    pub(crate) fn push_gather_body_frame(&mut self, def_file: Symbol) {
        let package = self.current_package_sym();
        self.push_block_frame(package, crate::sym!(""), None, None, Some(def_file), BlockFrame::Plain);
    }

    // Cost: O(1) amortized.
    fn push_block_frame(
        &mut self,
        package: Symbol,
        name: Symbol,
        line: Option<u32>,
        file: Option<Symbol>,
        def_file: Option<Symbol>,
        kind: BlockFrame,
    ) {
        let is_inlined = matches!(kind, BlockFrame::Inlined);
        let (callable_id, outer_id) = match kind {
            BlockFrame::Called { id, outer_id } => (id, outer_id),
            BlockFrame::Inlined | BlockFrame::Thunk | BlockFrame::Plain => (0, 0),
        };
        let invocation_id = self.async_state.take_invocation_id();
        // A block without a declaring file of its own (a `try` body, an
        // inlined bare block) belongs to the routine that lexically encloses
        // it: it inherits that frame's lexical package, so a name the
        // enclosing unit imported (`unit role R; use P;`) still resolves
        // inside it. Only a block with nothing around it asks the ambient unit.
        let lexical_package = match (def_file, self.routine_stack.last()) {
            (None, Some(enclosing)) => enclosing.lexical_package,
            _ => self.lexical_package_for_frame(def_file),
        };
        let frame = super::RoutineFrame {
            package,
            lexical_package,
            name,
            line,
            file,
            is_method: false,
            is_submethod: false,
            is_block: true,
            is_inlined_block: is_inlined,
            is_hidden_from_backtrace: false,
            def_file,
            invocation_id,
            callable_id,
            outer_id,
            code: 0,
            fixtures: 0,
            unit_scoped: false,
            fixtures_floor: 0,
            value_only_result: false,
            display: match kind {
                BlockFrame::Thunk => FrameDisplay::Thunk,
                _ => FrameDisplay::ByFlags,
            },
        };
        self.record_profile_routine_frame(&frame);
        self.routine_stack.push(frame);
    }

    /// Record the block of a `.map`/`.grep`/`.first` whose body is about to run
    /// in place for a whole loop, so that a warning or a backtrace from it names
    /// a block (see [`super::side_frames`]). Undone by
    /// [`Self::leave_loop_block_frame`].
    // Cost: O(1) amortized, plus O(b) for `executing_source_file_sym`.
    pub(crate) fn enter_loop_block_frame(&mut self) -> usize {
        let depth = self.routine_stack_len();
        let line = self.current_source_line();
        let file = self.executing_source_file_sym();
        let package = self.current_package_sym();
        self.routine_stack.side.enter_block(depth, package, line, file)
    }

    // Cost: O(1).
    pub(crate) fn leave_loop_block_frame(&mut self, entered: Option<usize>) {
        if let Some(saved) = entered {
            self.routine_stack.side.leave(saved);
        }
    }

    /// Record the exact routine entry only when the profiler consumer is
    /// armed.  Keeping this at the common frame-push boundary covers the fast,
    /// light, method, and closure dispatch paths with one implementation.
    ///
    /// `frame.file` is already the call site's lexical file
    /// (`Self::executing_source_file_sym`, resolved at push time by every
    /// `push_*_routine_with_location`), so this no longer needs its own
    /// outward walk over `routine_stack` to reconstruct it (#8743).
    pub(crate) fn record_profile_routine_frame(&self, frame: &super::RoutineFrame) {
        if crate::vm::vm_poll::profiler_armed() {
            // Every caller records the frame just before pushing it.
            crate::profile::record_routine_frame(frame, self.routine_stack.len() + 1);
        }
    }

    /// Find the unit-module package owning a routine or closure's body. EVAL
    /// units are not registered as modules themselves, but their parent unit
    /// is, so walk the same parent chain used by compilation-unit scoping.
    pub(crate) fn lexical_package_for_frame(&self, def_file: Option<Symbol>) -> Option<Symbol> {
        // An empty module metadata table decides the answer on its own: no
        // module has been declared or loaded anywhere, therefore no frame has
        // a lexical package. Answering that here rather than by walking the
        // chain is what avoids work on the hot path -- EVERY routine call runs
        // this check, and the
        // walk below costs a `Symbol::resolve` (a heap copy of the declaring
        // path), a re-intern of that copy, and a read of the process-global
        // `EVAL_UNIT_PARENTS` lock. On `benchmarks/bench-fib.raku`, which
        // declares no module and no `EVAL`, that dead work was 4.9% of the run
        // (#7788).
        //
        // Even the two lock reads are measurable per call (~50 instructions
        // on `bench-tak`), so the "both empty" answer is remembered for the
        // epoch it was seen under: the tables only grow, and an insert bumps
        // the epoch (`bump_unit_scope_epoch`).
        let epoch = crate::runtime::unit_scope_epoch();
        if self.module.no_module_packages_epoch.get() == epoch {
            return None;
        }
        // The memo answers before the two lock reads below: an entry is only
        // made once the tables are non-empty, and its epoch says they have not
        // changed since. With a module loaded (`use Test`) every routine call
        // used to pay both reads before reaching it (#7565).
        let ambient = if def_file.is_none() {
            Some(self.current_unit)
        } else {
            None
        };
        let memos = self.module.lexical_package_memo.get();
        if let Some(memo) = memos.iter().flatten().find(|memo| {
            memo.epoch == epoch && memo.def_file == def_file && memo.ambient_unit == ambient
        }) {
            return memo.package;
        }
        if self.module.world.unit_module_packages.read().is_empty()
            && self.module.world.module_source_packages.read().is_empty()
        {
            self.module.no_module_packages_epoch.set(epoch);
            return None;
        }
        // `def_file` is already interned; hand the `Symbol` straight to the
        // unit lookup instead of resolving it back into a `String` and making
        // `unit_of_source` re-intern that. Round-tripping a name through a
        // string is the pattern ADR-0037 removed from this very call path once
        // already.
        // Every routine call asks; the answer only changes when a table below
        // does, which bumps the epoch (#15048). The unit the walk starts from is
        // a function of `def_file` alone, except for a frame with no file, which
        // starts from the running unit.
        let start = def_file
            .map(|file| self.io.unit_of_source_sym(Some(file)))
            .unwrap_or(self.current_unit);
        let package = self.module.lexical_package_walk(def_file, start);
        self.module.lexical_package_memo.set([
            Some(crate::runtime::module_state::LexicalPackageMemo {
                epoch,
                def_file,
                ambient_unit: ambient,
                package,
            }),
            memos[0],
        ]);
        package
    }



    /// The fixture record of the innermost routine frame that has one: the
    /// invocant, `?CLASS` and `?ROLE` of the running method call
    /// (ADR-14633 §2.1).
    // Cost: O(1).
    #[inline]
    pub(crate) fn frame_fixtures(&self) -> Option<&super::routine_stack::FrameFixtures> {
        self.routine_stack.top_fixtures()
    }

    /// Continue a closure's creator record in the frame just pushed for the
    /// closure's call (ADR-14843).
    // Cost: O(1) amortized.
    #[inline]
    pub(crate) fn attach_closure_fixtures(&mut self, data: &crate::value::SubData) {
        if let Some(fixtures) = &data.fixtures {
            self.routine_stack.attach_fixtures_to_top(fixtures.clone());
        }
    }

    /// Open a scope whose `self` is `invocant`, keeping the innermost record's
    /// `?CLASS` and `?ROLE`; [`Self::end_scoped_fixtures`] closes it.
    // Cost: O(1) amortized.
    pub(crate) fn begin_scoped_invocant(&mut self, invocant: Value) -> usize {
        let mark = self.routine_stack.fixtures_len();
        let (class, role) = self
            .frame_fixtures()
            .map_or((None, None), |f| (f.class.clone(), f.role));
        self.routine_stack
            .push_scoped_fixtures(crate::value::frame_fixtures::FrameFixtures {
                invocant: Some(invocant),
                class,
                role,
            });
        mark
    }

    /// Open a scope whose `?CLASS` is `class` and which has no invocant: a
    /// class body. [`Self::end_scoped_fixtures`] closes it.
    // Cost: O(1) amortized.
    pub(crate) fn begin_class_scope(&mut self, class: Symbol) -> usize {
        let mark = self.routine_stack.fixtures_len();
        self.routine_stack
            .push_scoped_fixtures(crate::value::frame_fixtures::FrameFixtures {
                invocant: None,
                class: Some(Value::package(class)),
                role: None,
            });
        mark
    }

    /// Push a copy of `fixtures` as a scope; [`Self::end_scoped_fixtures`]
    /// closes it.
    // Cost: O(1) amortized.
    pub(crate) fn push_scoped_fixtures(
        &mut self,
        fixtures: crate::value::frame_fixtures::FrameFixtures,
    ) -> usize {
        let mark = self.routine_stack.fixtures_len();
        self.routine_stack.push_scoped_fixtures(fixtures);
        mark
    }

    /// Close the scope [`Self::begin_scoped_invocant`] opened.
    // Cost: O(1).
    pub(crate) fn end_scoped_fixtures(&mut self, mark: usize) {
        self.routine_stack.truncate_fixtures(mark);
    }

    /// Replace the invocant of the innermost record, which a
    /// [`Self::begin_scoped_invocant`] scope owns.
    // Cost: O(1).
    pub(crate) fn set_scoped_invocant(&mut self, invocant: Value) {
        if let Some(f) = self.routine_stack.top_fixtures_mut() {
            f.invocant = Some(invocant);
        }
    }

    /// The invocant of the running method frame's own record, by reference. An
    /// inlined bare block of the method runs under the method's record.
    // Cost: O(b), b = the inlined block frames on top.
    pub(crate) fn frame_invocant_ref(&self) -> Option<&Value> {
        if !self.routine_stack.running_routine_has_record() {
            return None;
        }
        self.routine_stack.top_fixtures()?.invocant.as_ref()
    }

    /// The invocant of the running method frame's own record, to write through:
    /// the place a mutating call on `self` (`self.push(...)`) changes. `None`
    /// when the running frame owns no record, looking through inlined bare blocks
    /// as [`Self::frame_invocant_ref`] does.
    // Cost: O(b), b = the inlined block frames on top.
    pub(crate) fn frame_invocant_mut(&mut self) -> Option<&mut Value> {
        if !self.routine_stack.running_routine_has_record() {
            return None;
        }
        self.routine_stack.top_fixtures_mut()?.invocant.as_mut()
    }


    /// The invocant of the frame just pushed for a call of a method run as a
    /// function, once its parameters are bound: [`crate::runtime::accessors_stack::function_invocant_arg`],
    /// or the default of a defaulted implicit invocant (`method ($c = 42:)`),
    /// which the binder alone could evaluate and left under the `self` key for
    /// this to take. Installed in the frame's record.
    // Cost: O(1) amortized.
    pub(crate) fn adopt_function_invocant(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        params: &[String],
        args: &[Value],
    ) -> Option<Value> {
        let invocant = function_invocant_arg(param_defs, params, args).or_else(|| {
            let defaulted = param_defs
                .first()
                .is_some_and(|pd| pd.name == "self" && pd.is_implicit_invocant() && pd.default.is_some());
            if defaulted {
                // frame-fixtures: allow -- the binder left the default there for this to take
                self.env.remove_sym(crate::symbol::wk::self_())
            } else {
                None
            }
        })?;
        self.install_function_invocant(invocant.clone());
        Some(invocant)
    }

    /// Before the parameters of such a call are bound: make its invocant the
    /// `self` that a parameter's default or `where` clause names
    /// (`method ($x = self) { }`, #25027), and whose attribute a parameter
    /// like `$!x` writes.
    // Cost: O(p), p = parameters; O(1) amortized more when one has such code.
    pub(crate) fn preset_function_invocant(
        &mut self,
        param_defs: &[crate::ast::ParamDef],
        params: &[String],
        args: &[Value],
    ) {
        let names_code = |pd: &crate::ast::ParamDef| {
            pd.default.is_some()
                || pd.where_constraint.is_some()
                || pd.sub_signature.is_some()
                || crate::value::attr_twigil_base(&pd.name).is_some()
        };
        if param_defs.iter().any(names_code)
            && let Some(invocant) = function_invocant_arg(param_defs, params, args)
        {
            self.install_function_invocant(invocant);
        }
    }

    /// Make `invocant` the `self` of the frame just pushed for a call of a
    /// method run as a function ([`crate::runtime::accessors_stack::function_invocant_arg`]): the frame's
    /// record, continued from the creator when the callee is a closure, takes
    /// it. The binder wrote no env key for it (ADR-14843).
    // Cost: O(1) amortized.
    pub(crate) fn install_function_invocant(&mut self, invocant: Value) {
        if self.routine_stack.last().is_some_and(|f| f.fixtures != 0) {
            if let Some(f) = self.routine_stack.top_fixtures_mut() {
                f.invocant = Some(invocant);
            }
            return;
        }
        let (class, role) = self
            .frame_fixtures()
            .map_or((None, None), |f| (f.class.clone(), f.role));
        self.routine_stack
            .attach_fixtures_to_top(crate::value::frame_fixtures::FrameFixtures {
                invocant: Some(invocant),
                class,
                role,
            });
    }

    /// A by-name store to a variable that may be `self`: when `name` is the
    /// invocant and the running frame owns a record, the record takes `value`
    /// and this answers `true`; otherwise the caller writes its env as before.
    // Cost: O(1).
    pub(crate) fn store_invocant_by_name(&mut self, name: &str, value: &Value) -> bool {
        if name != "self" {
            return false;
        }
        if let Some(slot) = self.frame_invocant_mut() {
            *slot = value.clone();
            return true;
        }
        // A method run as a function through a light call has no record: its
        // `self` parameter is a slot of the running code.
        if let Some(code) = self.running_code()
            && let Some(&slot) = code.local_slots_of(crate::symbol::wk::self_()).first()
            && let Some(local) = self.locals.get_mut(slot as usize)
        {
            *local = value.clone();
            return true;
        }
        false
    }

    /// The record a closure, gather or routine value created now captures:
    /// the running frame's own, else (a method body run as a function) one
    /// made of its `self` parameter, else the innermost one (ADR-14843).
    // Cost: O(1).
    pub(crate) fn capture_fixtures(&self) -> Option<crate::value::frame_fixtures::FrameFixtures> {
        let top = self.frame_fixtures();
        if self.routine_stack.last().is_some_and(|f| f.fixtures != 0) {
            return top.cloned();
        }
        match self.frame_invocant() {
            Some(invocant) => Some(crate::value::frame_fixtures::FrameFixtures {
                invocant: Some(invocant),
                class: top.and_then(|f| f.class.clone()),
                role: top.and_then(|f| f.role),
            }),
            None => top.cloned(),
        }
    }

    /// The invocant (`self`, `__ANON_STATE#`) of the innermost frame record.
    // Cost: O(1).
    #[inline]
    pub(crate) fn frame_invocant(&self) -> Option<Value> {
        if self.routine_stack.last().is_some_and(|f| f.fixtures != 0)
            && let Some(invocant) = self.frame_fixtures().and_then(|f| f.invocant.clone())
        {
            return Some(invocant);
        }
        // A method body run as a function (a `my method` code object called as
        // a sub, a Proxy's `FETCH`) has no record of its own: its invocant is
        // its `self` parameter, a local of the running code.
        // One that names its invocant binds the term `self` to it
        // (`compile_shared::body_with_self`).
        if let Some(code) = self.running_code()
            && let Some(slot) = code.self_slot()
            && let Some(value) = self.locals.get(slot as usize)
            && !value.is_nil()
        {
            return Some(value.clone());
        }
        if let Some(invocant) = self.frame_fixtures().and_then(|f| f.invocant.clone()) {
            return Some(invocant);
        }
        None
    }



    /// What the innermost method frame's record says a fixed name (`self`,
    /// `__ANON_STATE#`, `?CLASS`, `?ROLE`) holds, `None` when no record
    /// answers or the name is not a fixed one. An absent role is `None`, as
    /// an absent `?ROLE` env key is.
    // Cost: O(1).
    pub(crate) fn frame_fixture_value(&self, sym: Symbol) -> Option<Value> {
        let Some(fixtures) = self.frame_fixtures() else {
            return self.declaration_site_fixture(sym);
        };
        if sym == crate::symbol::wk::self_() {
            fixtures.invocant.clone()
        } else if sym == crate::symbol::wk::class_decl() {
            fixtures.class.clone()
        } else if sym == crate::symbol::wk::role_decl() {
            fixtures.role.map(Value::package)
        } else {
            None
        }
    }

    /// `?CLASS` / `?ROLE` of a plain named sub (no record of its own): the
    /// package it was declared in, when that is a class or role body. `self`
    /// has no declaration-site value (#16099).
    // Cost: O(1).
    fn declaration_site_fixture(&self, sym: Symbol) -> Option<Value> {
        let package = self.routine_stack.plain_sub_frame()?.package;
        let is_class_decl = sym == crate::symbol::wk::class_decl();
        let is_role_decl = sym == crate::symbol::wk::role_decl();
        if !(is_class_decl || is_role_decl) || package.as_str().is_empty() {
            return None;
        }
        let name = package.as_str();
        if self.types.is_role(name) {
            is_role_decl.then(|| Value::package(package))
        } else {
            (is_class_decl && self.types.has_class(name)).then(|| Value::package(package))
        }
    }

    pub(crate) fn pop_routine(&mut self) {
        if !self.lexicals.lexsub_call_cells.is_empty()
            && let Some(frame) = self.routine_stack.last()
        {
            self.lexicals.lexsub_call_cells.remove(&frame.invocation_id);
        }
        self.routine_stack.pop_discard();
    }

    /// The package of the frame `CALLER::` names — the one below the frame
    /// currently executing. A block frame carries the package its closure was
    /// created in, so a `subtest { ... }` body written in the test script
    /// answers the script's package rather than the module's.
    ///
    /// With no caller frame the caller is the mainline, whose package is the
    /// compilation unit's; a script's is `GLOBAL`. (A `unit module` mainline
    /// calling into another module would want that module's name here, but
    /// `current_package` has already moved on to the callee by this point, so
    /// it is not recoverable from the stack.)
    pub(crate) fn caller_frame_package(&self) -> String {
        self.caller_frame_package_at(1)
    }

    /// The package of the frame `depth` callers up (`CALLER::` is 1,
    /// `CALLER::CALLER::` is 2); GLOBAL once the walk passes the mainline. The
    /// caller of a `BEGIN` block is the package it stands in.
    // Cost: O(1); O(d) when that frame is outside every routine, d = call depth.
    pub(crate) fn caller_frame_package_at(&self, depth: usize) -> String {
        let len = self.routine_stack.len();
        if len > depth {
            return self.routine_stack[len - 1 - depth].package.resolve();
        }
        if len == 0 && crate::runtime::begin_fragment_imports::in_begin_fragment_run() {
            return self.current_package();
        }
        if len < depth {
            return "GLOBAL".to_string();
        }
        // The caller runs outside every routine: in the body of a package, or
        // in the mainline. The entry of the call it made knows.
        self.callframe_stack
            .iter()
            .rev()
            .find(|entry| entry.routine_depth == 0 && !entry.synthetic && !entry.eval_frame)
            .map_or_else(|| "GLOBAL".to_string(), |entry| entry.package.resolve())
    }

    /// How many `CALLER::` steps reach the nearest caller frame whose package
    /// differs from the running routine's -- the frame `CLIENT::` names. The
    /// mainline (depth `len`) answers when every live frame shares the package.
    // Cost: O(d), d = call depth walked until the package changes.
    pub(crate) fn client_frame_depth(&self) -> usize {
        let len = self.routine_stack.len();
        let Some(current) = self.routine_stack.last().map(|f| f.package) else {
            return 1;
        };
        (1..len)
            .find(|d| self.routine_stack[len - 1 - d].package != current)
            .unwrap_or(len)
            .max(1)
    }

    /// `package::name` of the routine that dynamically encloses the frame
    /// `CALLER::` names — walking down past any *block* frames (a bare
    /// `{ ... }`, a `for` body, a closure) starting at `caller_frame_package`'s
    /// same frame (`routine_stack[len - 2]`) to the nearest actual routine
    /// (`is_block == false`). `None` when no routine encloses it at all: the
    /// frame `CALLER::` names is the mainline, or (with fewer than two frames
    /// live) there is no caller frame to walk from in the first place.
    ///
    /// This is ADR-0037 §2.2's control-flow identity, stamped onto the
    /// pseudo-stash alongside the package so `EVAL ..., context => $ctx` can
    /// later classify the snippet's `return` (§2.3) instead of only naming
    /// its package (`caller_frame_package`, `stamp_stash_origin_package`).
    pub(crate) fn caller_frame_enclosing_routine(&self) -> Option<String> {
        let len = self.routine_stack.len();
        if len < 2 {
            return None;
        }
        self.routine_stack[..len - 1]
            .iter()
            .rev()
            .find(|f| !f.is_block)
            .map(|f| {
                crate::qualified::qualified(f.package, f.name)
                    .as_str()
                    .to_string()
            })
    }

    /// The compilation unit the frame `CALLER::` names belongs to — the
    /// compunit-scoping counterpart of [`Self::caller_frame_package`], stamped
    /// onto the pseudo-stash so `EVAL ..., context => $ctx` can compile the
    /// snippet with the *caller's* import visibility rather than that of the
    /// module which happens to call `EVAL` (#7837).
    ///
    /// Same walk as [`Self::executing_unit_sym`], started one frame lower: a
    /// block frame carries no `def_file` of its own and belongs to whatever
    /// encloses it, so it is skipped. With no caller frame at all the caller is
    /// a mainline, whose unit is the one currently being loaded or run — which
    /// is what `?FILE` (`current_source_file_sym`) names, exactly as
    /// `executing_unit_sym` falls back to.
    pub(crate) fn caller_frame_unit(&self) -> Symbol {
        let len = self.routine_stack.len();
        if len >= 2 {
            for frame in self.routine_stack[..len - 1].iter().rev() {
                match frame.def_file {
                    Some(file) => return self.io.unit_of_source_sym(Some(file)),
                    None if frame.is_block => continue,
                    None => break,
                }
            }
        }
        self.io.unit_of_source_sym(self.current_source_file_sym())
    }

    /// The file the code currently executing was *defined* in — the module path
    /// for a routine that came from a `use`d module, the script otherwise.
    ///
    /// `?FILE` in env only tracks the unit being *loaded*, so once a module's
    /// mainline has finished it reads the script again; a routine's own file
    /// survives on its frame as `def_file`. Backtrace rendering already prefers
    /// `def_file` the same way (`vm_helpers.rs`); `callframe` needs it so a frame
    /// running inside a module reports the module, which is how a test framework
    /// walks past its own frames to find the caller's failure site.
    ///
    /// An *inlined* bare block records no `def_file` of its own — it belongs to
    /// the routine that lexically encloses it — so such a frame is skipped in
    /// favour of the frame below it. A block that came from a closure value does
    /// carry one and is answered directly, which is what keeps a block written
    /// in the caller's file attributed there even while a module invokes it.
    pub(crate) fn executing_source_file(&self) -> Option<String> {
        self.executing_source_file_sym().map(|file| file.resolve())
    }

    /// The module file of code running with no frame of its own over the
    /// consuming frame: a lazy `.map`/`.grep` callback pulled by another
    /// unit's routine, or a multi candidate's signature being matched
    /// (`LexicalState::candidate_scope_unit`). A closure that code mints is in
    /// that file, not the consumer's.
    // Cost: O(1).
    fn unframed_callback_file(&self) -> Option<Symbol> {
        let (unit, depth) = self.lexicals.candidate_scope_unit?;
        (depth == self.routine_stack.len() && unit != crate::runtime::main_unit()).then_some(unit)
    }

    /// `Symbol` form of [`Self::executing_source_file`] — allocation-free,
    /// like [`Self::current_source_file_sym`] is for [`Self::current_source_file`].
    ///
    /// This is the file a `RoutineFrame` push records as its CALL SITE
    /// (`push_routine_with_location` and its method/block siblings): the site
    /// is in the body of whichever frame is on top of `routine_stack` right
    /// now (the caller, before the new frame is pushed), so it is the same
    /// walk `executing_source_file` does for "what file is running", not
    /// [`Self::current_source_file_sym`]'s dynamically-scoped `?FILE`. `?FILE`
    /// only tracks the unit currently *loading*, so it had already reverted to
    /// the importer's path by the time a `use`d module's own routine called
    /// another — filing the callee's call site under the script instead of the
    /// module that actually made the call ([#8743](https://github.com/tokuhirom/mutsu/issues/8743)).
    pub(crate) fn executing_source_file_sym(&self) -> Option<Symbol> {
        if let Some(file) = self.unframed_callback_file() {
            return Some(file);
        }
        // The code of a running `EVAL` is its own compunit (`EVAL_<n>`): the
        // frames below its entry depth are its caller's, whose file it is not
        // (#19244 -- a `do { }` block frame inside an `EVAL` that a module
        // routine ran was stamped with the module's file).
        let eval = self.routine_stack.side.innermost_eval();
        let floor = eval.map_or(0, |e| e.depth);
        for frame in self.routine_stack.iter().skip(floor).rev() {
            match frame.def_file {
                Some(file) => return Some(file),
                None if frame.is_block => continue,
                None => return self.current_source_file_sym(),
            }
        }
        match eval {
            Some(e) => e.frame.def_file,
            None => self.current_source_file_sym(),
        }
    }

    /// [`Self::executing_source_file`], corrected for code running directly in
    /// a module's own top-level mainline while an unrelated routine call is
    /// still on `routine_stack` — the file-level counterpart of
    /// [`Self::executing_unit_sym_for_module_load`], and correct for exactly
    /// the same reason (see `module_loading_unit_stack`'s doc comment): a
    /// module body runs via `run_block`, which pushes no routine frame, so the
    /// plain frame walk answers whichever routine is still below it.
    ///
    /// Without it, `use`ing a module from inside an `EVAL` that itself runs
    /// inside a routine stamped every routine the module declares with the
    /// *calling* module's file — which then anchored the loaded module's own
    /// `sub EXPORT` to the wrong compunit and made its qualified
    /// self-reference (`Terminal::ANSI::OO.new` inside
    /// `Terminal/ANSI/OO.rakumod`'s own `EXPORT`) fail the #7797 visibility
    /// gate. That is the shape `Test.rakumod`'s `use-ok` produces (#7837).
    ///
    /// The corrected answer is `?FILE` ([`Self::current_source_file`]), NOT the
    /// unit symbol on `module_loading_unit_stack`, even though the two name the
    /// same file for a plain module mainline. `?FILE` is the dynamically-scoped
    /// "unit being compiled" marker, so [`Self::enter_source_file`] can retarget
    /// it — which it does for a deferred **role body**, re-run at each
    /// composition from the composing scope (`RoleDef::decl_file`). The unit
    /// stack still names the composing module there, so reading it would stamp
    /// the role's own lexical subs with the wrong file and make the role's
    /// methods unable to call them (zef's `role Plugin`'s `sub DEBUG`, caught by
    /// the bundled-library gate).
    /// [`Self::executing_source_file_for_module_load`] as a symbol, without
    /// building a `String`.
    // Cost: O(f), f = routine frames walked.
    pub(crate) fn executing_source_file_for_module_load_sym(&self) -> Option<Symbol> {
        if let Some(&(_, depth_at_push)) = self.module.module_loading_unit_stack.last()
            && self.routine_stack.len() == depth_at_push
        {
            return self.current_source_file_sym();
        }
        self.executing_source_file_sym()
    }

    pub(crate) fn executing_source_file_for_module_load(&self) -> Option<String> {
        if let Some(&(_, depth_at_push)) = self.module.module_loading_unit_stack.last()
            && self.routine_stack.len() == depth_at_push
        {
            return self.current_source_file();
        }
        self.executing_source_file()
    }

    /// Current routine-stack depth. Paired with [`Self::truncate_routine_stack`] so a
    /// structured execution boundary (block scope, try/catch) can record its
    /// entry depth and restore it on exit, exception-safely.
    pub(crate) fn routine_stack_len(&self) -> usize {
        self.routine_stack.len()
    }

    /// The routine depth the lazy-pull suspension compares: the frames a pull
    /// driver cannot snapshot, so an inlined bare block (a `for` body that has
    /// phasers runs as one, in the driver's own frame) does not count. Neither
    /// does a `try` body or a bare block with a `CATCH`: it is a callframe for
    /// backtraces but runs in place, with no declaring file of its own, so a
    /// `take` inside `for 1..* { try { take $_ } }` can still suspend at the
    /// take (otherwise the deferred suspension was never consumed and the
    /// pull ran forever).
    // Cost: O(d), d = depth of the routine stack.
    pub(crate) fn lazy_pull_routine_depth(&self) -> usize {
        self.routine_stack
            .iter()
            .filter(|frame| !frame.is_inlined_block && !(frame.is_block && frame.def_file.is_none()))
            .count()
    }

    /// The innermost routine frame goes on as invocation `id`, which it was
    /// when it parked. The cells its call just bound move along.
    // Cost: O(1).
    pub(crate) fn resume_invocation(&mut self, id: u64) {
        let Some(fresh) = self.routine_stack.resume_top_as(id) else {
            return;
        };
        if let Some(cells) = self.lexicals.lexsub_call_cells.remove(&fresh) {
            self.lexicals.lexsub_call_cells.insert(id, cells);
        }
    }

    /// Drop routine frames down to `len`. Used by block/try executors to remove
    /// the bare-block callframe they pushed (and reclaim any frames a nested
    /// bare block leaked when its body threw past its own cleanup).
    pub(crate) fn truncate_routine_stack(&mut self, len: usize) {
        if !self.lexicals.lexsub_call_cells.is_empty() && len < self.routine_stack.len() {
            for frame in &self.routine_stack[len..] {
                self.lexicals.lexsub_call_cells.remove(&frame.invocation_id);
            }
        }
        self.routine_stack.truncate(len);
    }

    /// The innermost frame's code object, built on demand for a lazy routine
    /// frame (see `CodeFrame`).
    pub(crate) fn block_stack_top(&self) -> Option<Value> {
        self.block_stack
            .last()
            .map(|frame| self.code_frame_value(frame))
    }

    pub(crate) fn push_block(&mut self, val: Value) {
        self.block_stack.push(CodeFrame::Ready(val));
    }

    /// Push a named routine's frame without building its `Sub`; a reader
    /// materializes it (`Interpreter::code_frame_value`).
    pub(crate) fn push_lazy_block(&mut self, code: LazyRoutineCode) {
        self.block_stack
            .push(CodeFrame::Lazy(std::sync::Arc::new(code)));
    }

    pub(crate) fn pop_block(&mut self) {
        self.block_stack.pop();
    }

    /// Stringify a value, calling the `.Str` method for Instance and Package types.
    pub(crate) fn stringify_value(&mut self, value: Value) -> Result<String, RuntimeError> {
        match value.view() {
            ValueView::Instance { .. } | ValueView::Package(_) => {
                let result = self.call_method_with_values(value, "Str", vec![]);
                // A type object warns and is the empty string: the caller goes
                // on with that.
                Ok(self.settle_native_warning(result)?.to_string_value())
            }
            _ => {
                self.reify_for_pure_text(&value)?;
                Ok(value.to_string_value())
            }
        }
    }


    /// Check if a value can respond to a given method name.
    pub(crate) fn value_can_method(&mut self, value: &Value, method: &str) -> bool {
        // ADR-0019 Phase E box E11: the arity-cascade catalog
        // (`Interpreter::e2_native_method_exists`) replaces a dummy-0-arg-only
        // `native_method_0arg` probe here, which missed every 1-arg-or-later
        // native method entirely (`can-ok "abc", "substr"` / `"index"` failed
        // even though `raku` passes both -- a real gap, not a style choice).
        let method_sym = crate::symbol::Symbol::intern(method);
        if self.e2_native_method_exists(value, method_sym.as_str()) {
            return true;
        }
        // For instances, check class methods -- and the auto-generated public
        // accessor of a `has $.x`, which in Raku is an ordinary method of its
        // declaring class and so is exactly as `can`-able as a written one.
        // `class_has_method` only walks the method tables, so `can-ok $obj,
        // 'attr'` answered False for every accessor while `$obj.can('attr')`
        // (which goes through `resolve_user_method_or_accessor`) answered True
        // -- the two disagreed about the same question. That is what left
        // `Template::Nest::Fast` failing its `can-ok` sweep on six of seven
        // names.
        if let ValueView::Instance { class_name, .. } = value.view()
            && (self.types.class_has_method(class_name.as_str(), method)
                || self.types.has_public_accessor(class_name.as_str(), method))
        {
            return true;
        }
        // `Attribute` objects answer their MOP methods inline (no class
        // methods table), so `can` / a role's `method package {...}` stub
        // check would otherwise report them absent (Injector's
        // `$attr does Injector::Injected::Attribute`).
        if let ValueView::Instance { class_name, .. } = value.view()
            && crate::value::attribute_class::is_attribute_class(class_name)
            && is_attribute_mop_method(method)
        {
            return true;
        }
        // The reflective `Variable` object a `trait_mod:<is>(Variable:D ...)`
        // handler receives answers `var` / `name` inline too.
        if let ValueView::Instance { class_name, .. } = value.view()
            && class_name == crate::sym!("Variable")
            && matches!(method, "var" | "name" | "block" | "willdo")
        {
            return true;
        }
        // For type objects (`Chemistry::Elements.^can(...)` / `can-ok $type,
        // ...`), resolve methods against the named class's MRO too — a type
        // object can do any of its class's methods, not just the universal set.
        if let ValueView::Package(class_name) = value.view()
            && (self.types.class_has_method(class_name.as_str(), method)
                || self.types.has_public_accessor(class_name.as_str(), method))
        {
            return true;
        }
        // Universal methods available on all values
        matches!(
            method,
            "WHAT"
                | "say"
                | "print"
                | "put"
                | "gist"
                | "Str"
                | "Int"
                | "Num"
                | "Bool"
                | "Numeric"
                | "Real"
                | "so"
                | "not"
                | "defined"
                | "isa"
                | "can"
                | "does"
                | "ACCEPTS"
                | "raku"
                | "perl"
                | "clone"
                | "new"
        )
    }

    /// `take val`: add it to the innermost `gather`, past the sequence of a
    /// loop used as an expression.
    // Cost: O(1) amortized, plus the loop sequences passed by.
    pub(crate) fn take_value(&mut self, val: Value) -> Result<(), RuntimeError> {
        let reads_values = (val.is_container_ref() || val.holds_proxy())
            && self
                .async_state
                .taking_gather()
                .is_some_and(|gather| gather.reads_values);
        let val = if !reads_values {
            val
        } else if val.holds_proxy() {
            self.fetch_proxy_for_store(val.deref_container())?
        } else {
            val.deref_container()
        };
        let gathers = &mut self.async_state.gathers;
        match gathers.iter().rposition(|gather| !gather.loop_values) {
            Some(depth) if depth + 1 < gathers.len() => {
                // Only the innermost pull can suspend here; the end of the
                // loop's pull tells this gather (`close_gather`).
                push_taken(&mut gathers[depth].items, val);
                Ok(())
            }
            _ => self.take_innermost(val),
        }
    }

    /// Add `val` to the innermost collector, and suspend its pull once it has
    /// what it wants.
    // Cost: O(1) amortized (O(k) for a Slip of k elements).
    pub(crate) fn take_innermost(&mut self, val: Value) -> Result<(), RuntimeError> {
        let call_depth = self.call_frames.len();
        let routine_depth = self.lazy_pull_routine_depth();
        let chain_frame = self.gather_chain_frame_here(routine_depth);
        if let Some(gather) = self.async_state.gathers.last_mut() {
            push_taken(&mut gather.items, val);
            if let Some(limit) = gather.limit
                && gather.items.len() >= limit
            {
                let taken = gather.items.len();
                // A take inside a routine call NESTED under the lazy-pull
                // driver cannot suspend soundly AT THE TAKE (the driver
                // snapshots only its own frame; the signal would unwind the
                // callee and corrupt the saved ip/stack — see
                // `lazy_pull_entry_call_depth` or
                // `lazy_pull_entry_routine_depth`). It can still suspend at
                // the next iteration boundary of a condition-driven loop that
                // lives in the driver's OWN frame, which is reached only after
                // the callee has returned: park the deferred-suspension flag
                // and let that boundary consume it (the consumption sites
                // check the frame depth themselves). Without this the pull
                // collected eagerly and forever whenever the gather body's
                // only takes came from a nested call under an infinite loop
                // (`gather { loop { self!bitmap(...) } }`, EuclideanRhythm).
                let nested_vm_call = self
                    .async_state
                    .lazy_pull_entry_call_depth
                    .is_some_and(|entry| call_depth > entry);
                let nested_interpreter_call = self
                    .async_state
                    .lazy_pull_entry_routine_depth
                    .is_some_and(|entry| routine_depth > entry);
                // A frame on the pull's chain can be parked and rebuilt
                // (#23779), so a take it makes itself suspends like one in
                // the body.
                let on_chain = (nested_vm_call || nested_interpreter_call) && chain_frame;
                if (nested_vm_call || nested_interpreter_call) && !on_chain {
                    self.async_state.gather_suspend_pending = true;
                    return Ok(());
                }
                let defers = self.async_state.take_defer_to_op_end
                    && (!self.async_state.take_defer_bounded
                        || taken < limit.saturating_add(HANDLER_TAKE_OVERSHOOT));
                if defers {
                    // Inside an opcode that takes once per element (`@a».take`):
                    // it cannot be resumed mid-iteration, so let it finish (its
                    // iteration is finite) and suspend at its own end
                    // (`suspend_after_take_deferring_op`). No overshoot
                    // backstop: signalling here would drop the rest of its
                    // elements (#9785).
                    self.async_state.gather_suspend_pending = true;
                    return Ok(());
                }
                if self.async_state.lazy_take_boundary_defer
                    && !self.async_state.take_defer_to_op_end
                {
                    // Inside a condition-driven loop: defer the suspension to
                    // the loop's iteration boundary (`gather_suspend_pending`)
                    // — suspending at the take itself replays the statements
                    // between the take and the iteration end on resume. The
                    // overshoot backstop still signals here if no boundary is
                    // ever reached.
                    self.async_state.gather_suspend_pending = true;
                    if !on_chain && taken >= limit.saturating_add(64) {
                        self.async_state.gather_suspend_pending = false;
                        return Err(RuntimeError::new(
                            "__mutsu_lazy_gather_take_limit_reached__",
                        ));
                    }
                } else {
                    return Err(RuntimeError::new(
                        "__mutsu_lazy_gather_take_limit_reached__",
                    ));
                }
            }
        }
        Ok(())
    }

    /// Whether a deferred lazy-pull suspension (`gather_suspend_pending`) may
    /// be taken at the iteration boundary the caller has just reached.
    ///
    /// The pull driver can only snapshot and resume its OWN frame and the
    /// frames on its chain (`vm_gather_chain`), so only a loop running in one
    /// of them is a sound suspension point. A loop inside any other routine
    /// the gather body called
    /// must leave the flag set and keep running: the flag survives the
    /// callee's return and the gather body's own loop consumes it one boundary
    /// later.
    pub(crate) fn gather_suspend_boundary_reached(&self) -> bool {
        if !self.async_state.gather_suspend_pending {
            return false;
        }
        // A loop inside an op that defers its takes to its own end (the block
        // of a `Lock.protect`) is no point to suspend at either: that op
        // cannot be re-entered in the middle.
        if self.async_state.take_defer_to_op_end {
            return false;
        }
        let outside_vm_call = self
            .async_state
            .lazy_pull_entry_call_depth
            .is_none_or(|entry| self.call_frames.len() <= entry);
        let outside_interpreter_call = self
            .async_state
            .lazy_pull_entry_routine_depth
            .is_none_or(|entry| self.lazy_pull_routine_depth() <= entry);
        (outside_vm_call && outside_interpreter_call)
            || self.gather_chain_frame_here(self.lazy_pull_routine_depth())
    }








    /// The package currently in scope, as an owned `String`. Prefer
    /// [`Self::current_package_str`] or [`Self::current_package_sym`] on a hot
    /// path: this one allocates.
    // Cost: O(n), n = package name length (one allocation).
    /// `<current package>::<name>`, built once per pair (see
    /// [`crate::qualified::qualified`]); the interner's own `&'static str`.
    // Cost: O(|name|) for the name's lookup hash, then one memo probe.
    pub(crate) fn current_package_qualified(
        &self,
        name: impl crate::qualified::NamePart,
    ) -> &'static str {
        crate::qualified::qualified(self.current_package_sym(), name.name_sym()).as_str()
    }

    /// Whether the current package is exactly `GLOBAL` (an unset, empty
    /// package is not; see [`Self::current_package_is_global`] for both).
    // Cost: O(1).
    pub(crate) fn current_package_is_global_name(&self) -> bool {
        self.current_package_sym() == crate::symbol::wk::global_package()
    }

    pub(crate) fn current_package(&self) -> String {
        self.current_package_str().to_owned()
    }

    /// The package currently in scope, borrowed from the symbol table.
    // Cost: O(1).
    #[inline]
    pub(crate) fn current_package_str(&self) -> &'static str {
        self.current_package_sym().as_str()
    }

    /// Switch `current_package` to the package a gather body was WRITTEN in
    /// ([`crate::value::GatherOrigin::package`]), and hand back the caller's
    /// own package to restore once the pull is done. A bare call in the body
    /// resolves against `current_package` at run time, but the body is pulled
    /// lazily, possibly from another package: a `gather { helper() }` written
    /// in a class method whose `sub helper` is lexical to the class body must
    /// still find it (Concurrent::Trie's `entries` gather). `None` for a list
    /// with no origin (an `EVAL`-built gather): `current_package` stays.
    // Cost: O(1).
    pub(crate) fn enter_gather_package(&mut self, list: &crate::value::LazyList) -> Option<Symbol> {
        let origin = list.origin.as_ref()?;
        let saved = self.current_package_sym();
        self.set_current_package_sym(origin.package);
        Some(saved)
    }

    /// [`Self::enter_gather_package`] plus the gather's frame record: the
    /// body runs with the `self` and `?CLASS` of the method it was written in.
    // Cost: O(1) amortized.
    pub(crate) fn enter_gather_scope(&mut self, list: &crate::value::LazyList) -> GatherScope {
        GatherScope {
            package: self.enter_gather_package(list),
            fixtures_mark: list
                .fixtures
                .clone()
                .map(|f| {
                    let mark = self.routine_stack.fixtures_len();
                    self.routine_stack.push_scoped_fixtures(f);
                    mark
                }),
        }
    }

    /// Undo [`Self::enter_gather_scope`].
    // Cost: O(1).
    pub(crate) fn leave_gather_scope(&mut self, scope: GatherScope) {
        if let Some(pkg) = scope.package {
            self.set_current_package_sym(pkg);
        }
        if let Some(mark) = scope.fixtures_mark {
            self.routine_stack.truncate_fixtures(mark);
        }
    }


    /// The current package as an interned `Symbol`, read from the atomic mirror
    /// of `current_package`. Cheap enough (one relaxed load) for per-call use on
    /// the hot dispatch path, where `current_package()`'s `String` clone is not.
    pub(crate) fn current_package_sym(&self) -> Symbol {
        Symbol::from_id(
            self.current_package_sym
                .load(std::sync::atomic::Ordering::Relaxed),
        )
    }

    /// Whether `current_package` is the "no package" case — unset, or the
    /// default top-level `GLOBAL`.
    ///
    /// Read from the interned mirror: one relaxed atomic load and two id
    /// compares. The spelling this replaces — `let cur = self.current_package();
    /// cur.is_empty() || cur == "GLOBAL"` — takes the `RwLock` and clones the
    /// package name onto the heap to compare it against two literals, and the
    /// `GetGlobal` fast-hit gate in `exec_one_dispatch` asks it on every
    /// unqualified global read: 1,091,175 of the 1,449,126 `String` clones
    /// `current_package()` made in a ten-decode `JSON::Fast` profile came from
    /// that one line.
    #[inline]
    pub(crate) fn current_package_is_global(&self) -> bool {
        let sym = self.current_package_sym();
        sym == crate::symbol::wk::empty_package() || sym == crate::symbol::wk::global_package()
    }

    pub(crate) fn set_current_package(&mut self, pkg: String) {
        let sym = Symbol::intern(&pkg);
        self.set_current_package_sym(sym);
    }

    /// Switch `current_package` to the package `sym` names.
    // Cost: O(1).
    #[inline]
    pub(crate) fn set_current_package_sym(&mut self, sym: Symbol) {
        self.current_package_sym
            .store(sym.id(), std::sync::atomic::Ordering::Relaxed);
    }

    /// Switch `current_package` to `sym`'s package, returning an RAII guard
    /// that restores the previous value when dropped -- on normal control flow
    /// OR when a Rust panic unwinds through the guarded call.
    ///
    /// Several call-dispatch functions (`call_compiled_closure_with_topic`,
    /// `call_compiled_function_named_inner`) temporarily switch
    /// `current_package` to the callee's declaring package for the duration
    /// of the call, then restore it with a plain `self.set_current_package(saved)`
    /// statement near the end of the function. A Rust panic caught at an
    /// outer `catch_unwind` boundary (`run_inner_guarded`/`run_range_guarded`)
    /// skips straight past that statement -- only `Drop` runs on unwind -- so
    /// `current_package` was left as the panicking callee's own package
    /// instead of the caller's, and the very next unqualified call resolved
    /// against the wrong package ("Unknown function: ..."). See
    /// `todo/deep/panic-unwind-leaks-side-channel-call-state.md`.
    ///
    /// Returns a guard rather than fixing the field via the `call_frames`
    /// recovery pop-loop (`recover_call_frames_after_panic`) because the
    /// switch does not happen at `push_call_frame()` time in either caller --
    /// moving it there would require restructuring both dispatch functions.
    /// An RAII guard self-heals regardless of what a future unwind boundary
    /// looks like.
    ///
    /// Takes the target package as a `Symbol` only: the `String` the backing
    /// store holds is recoverable from it (`Symbol::as_str` is an indexed read
    /// out of the per-thread resolve table), so the `pkg: String` this used to
    /// take was pure per-call allocation at every call site — and the sites
    /// that had only a `Symbol` were spelling it `sym.as_str().to_string()`
    /// just to satisfy the signature, then paying `Symbol::intern` to get the
    /// symbol back. Three call sites, all of which hold the symbol already
    /// (`CompiledFunction::package_sym`, `SubData::package`); see #8686 Phase 1.
    ///
    /// **Entering the package that is already current is free.** The switch and
    /// its restore are then both no-ops, so neither is performed: the common
    /// shape on the hot path is a routine calling a sibling in its own package
    /// (every `JSON::Fast` helper calling the next), which used to pay two
    /// `String` allocations and three `RwLock` acquisitions to write back the
    /// value that was already there. The guard is still returned, and still
    /// restores on drop if the *body* moved `current_package` — only the
    /// redundant writes are skipped, so no caller has to reason about whether
    /// the switch happened.
    pub(crate) fn enter_package_guarded_sym(&mut self, sym: Symbol) -> CurrentPackageGuard {
        let saved_sym_id = self.current_package_sym().id();
        if sym.id() != saved_sym_id {
            self.set_current_package_sym(sym);
        }
        CurrentPackageGuard {
            pkg_sym: std::sync::Arc::clone(&self.current_package_sym),
            saved_sym_id,
        }
    }

    /// Switch to the package the closure `data` was written in, for its body.
    /// `None` when that package is already current.
    ///
    /// `GLOBAL` counts: a block declared at file scope and *invoked from a
    /// module* (`Test::Util`'s `group-of` calling the caller's block) must
    /// still declare its classes in `GLOBAL`, not in the module's package.
    /// Skipping the restore for GLOBAL left the callee's package in place, so
    /// `group-of { … my class Foo {} … }` named the class `Test::Util::Foo`
    /// and every message quoting it diverged from raku
    /// (roast/integration/error-reporting.t).
    ///
    /// The scope of a role's composition is a package to run in, though it is
    /// spelled like a routine's (#24528).
    ///
    /// A block of a role's method carries the role as its package; called in
    /// the composition its method runs in, it stays there.
    // Cost: O(1); O(n), n = the length of the running package's name, in a
    // role body's composition scope.
    pub(crate) fn enter_closure_package(
        &mut self,
        data: &crate::value::SubData,
    ) -> Option<CurrentPackageGuard> {
        let pkg = data.package.as_str();
        let current = self.current_package_sym();
        (data.package != current
            && !pkg.is_empty()
            && !self.runs_in_composition_of(data.package, current)
            && (!crate::runtime::utils::has_routine_scope_marker(pkg)
                || self.is_composition_scope(data.package)))
        .then(|| self.enter_package_guarded_sym(data.package))
    }

    /// The packages a *bare* (unqualified) routine name is looked up in. A
    /// method's declaring compunit package follows its owning class, before
    /// unrelated enclosing namespaces; the walk always ends at `GLOBAL`.
    ///
    /// A `class` declared inside a `module` is registered under the
    /// module-qualified name (`NL::Searcher` for `class Searcher` in
    /// `unit module NL`), so stripping one `::` segment at a time reproduces the
    /// lexical nesting the declaration came from: a method of `NL::Searcher`
    /// calling a bare `cannon-name` must find `NL`'s `cannon-name`, exactly as
    /// raku's lexical lookup does. Before this existed, bare-name lookup jumped
    /// straight from the current package to `GLOBAL`, so the module's own subs
    /// were invisible to its classes' methods (the `NativeLibs`/`DBIish`
    /// blocker).
    ///
    /// The common case — mainline code under `GLOBAL` — returns a single
    /// element, so callers pay one small `Vec` for what used to be two
    /// hard-coded `format!`s.
    ///
    /// NOTE: for a *compound declared name* (`class HTTP::HPACK::Decoder { ...
    /// }` written at file scope), the `::` segments are not real lexical scopes
    /// in raku — but this walk must still cross them, because they are also how
    /// mutsu models a module compunit's *file-scope* lexicals: `HTTP::HPACK`'s
    /// own `sub decode-int` is registered under `HTTP::HPACK` and reached from
    /// `HTTP::HPACK::Decoder`'s methods only by stripping a segment. Cutting the
    /// walk there breaks every bundled module written in that (very common)
    /// shape. The compound-name distinction is enforced for *type* names, where
    /// a precise registration-time record exists — see
    /// `Registry::compound_declared_types`.
    pub(crate) fn bare_name_packages(&self) -> Vec<String> {
        self.bare_name_packages_syms()
            .iter()
            .map(|s| s.as_str().to_string())
            .collect()
    }

    /// The bare-name package chain for running inside `package` (no lexical
    /// package), unmemoized: for a rare fallback probe, not a hot path.
    // Cost: O(d), d = nesting depth of `package`.
    pub(crate) fn bare_name_packages_for(&self, package: Symbol) -> Vec<String> {
        compute_bare_name_packages(package, None)
            .iter()
            .map(|s| s.as_str().to_string())
            .collect()
    }

    /// [`Self::bare_name_packages`] as interned symbols, memoized on the only
    /// two inputs it reads (see [`ResolutionCaches::bare_name_packages_memo`](crate::runtime::resolution_caches::ResolutionCaches::bare_name_packages_memo)).
    ///
    /// This is the form every hot caller should use: the answer is an `Arc`
    /// clone rather than a fresh `Vec<String>` with a `String` per enclosing
    /// package, and the symbols compare by id instead of by `memcmp`. The
    /// `Vec<String>` wrapper above stays for the handful of callers that hand
    /// the names to something wanting owned strings.
    pub(crate) fn bare_name_packages_syms(&self) -> crate::runtime::BareNamePackages {
        let cur_sym = self.current_package_sym();
        // While a candidate is being matched there is no frame of it yet: its
        // `where` clause and defaults name the routines of the compunit it was
        // declared in, not those of the frame that is calling.
        let lexical_sym = self.candidate_scope_lexical_package().or_else(|| {
            self.routine_stack
                .last()
                .and_then(|frame| frame.lexical_package)
        });
        if let Some(hit) = self
            .caches
            .bare_name_packages_memo
            .borrow()
            .get(&(cur_sym, lexical_sym))
        {
            return hit.clone();
        }
        let computed: crate::runtime::BareNamePackages =
            compute_bare_name_packages(cur_sym, lexical_sym);
        self.caches
            .bare_name_packages_memo
            .borrow_mut()
            .insert((cur_sym, lexical_sym), computed.clone());
        computed
    }


    /// Interior-mutable variant for the `&self` regex matcher: the package is
    /// an atomic symbol id, so a temporary switch (e.g. into a cross-package
    /// grammar subrule's defining package while parsing its body) does not need
    /// `&mut self`.
    ///
    /// Takes the package as an interned `Symbol`: the matcher threads one
    /// (rather than a `&str`) down its whole call chain, and this switch is the
    /// one place on that chain that has to materialize the text
    /// ([#7576](https://github.com/tokuhirom/mutsu/issues/7576)).
    pub(crate) fn set_current_package_shared_sym(&self, sym: Symbol) {
        self.current_package_sym
            .store(sym.id(), std::sync::atomic::Ordering::Relaxed);
    }
}

/// The invocant a method run as a function (a method literal, a `my
/// method` handed to a Proxy) is called with: its leading implicit `self`
/// parameter takes the first positional argument. `None` for any other
/// callable.
// Cost: O(a) in the leading named arguments.
pub(crate) fn function_invocant_arg(
    param_defs: &[crate::ast::ParamDef],
    params: &[String],
    args: &[Value],
) -> Option<Value> {
    let implicit = match param_defs.first() {
        Some(pd) => {
            (pd.name == "self" && pd.is_implicit_invocant())
                // An invocant the declaration names (`method m($s: $x)`), or
                // the anonymous one of a method handed out as an object
                // (`^find_method`).
                || pd.is_invocant
        }
        None => {
            params.first().is_some_and(|p| p == "self")
                && !crate::ast::param_names_declare_self_lexical(params)
        }
    };
    let mut positional = args
        .iter()
        .filter(|v| !matches!(v.view(), ValueView::Pair(_, _)));
    if implicit {
        // The invocant is the object, not the caller's variable holding
        // it (`m($o, 5)` runs `$o.&m(5)`).
        return positional.next().map(|v| match v.view() {
            ValueView::VarRef { value, .. } => value.deref_container(),
            _ => v.deref_container(),
        });
    }
    // An explicit invocant spelled `$self:` takes the leading positional.
    // A plain routine's ordinary `$self` parameter is a lexical of its
    // own (`LEX_SELF`), never the invocant: a creator's record answers
    // the `self` term.
    let mut index = 0usize;
    for pd in param_defs {
        if pd.named || pd.slurpy || pd.double_slurpy {
            continue;
        }
        if pd.is_invocant && pd.declares_self_lexical() {
            return positional.nth(index).cloned();
        }
        index += 1;
    }
    None
}

/// Methods of `Attribute` handled inline in `methods_instance_ops.rs`.
// Cost: O(1), a match over a fixed set of names.
fn is_attribute_mop_method(method: &str) -> bool {
    matches!(
        method,
        "set_build"
            | "name"
            | "type"
            | "has_accessor"
            | "set_rw"
            | "rw"
            | "readonly"
            | "required"
            | "build"
            | "get_value"
            | "set_value"
            | "package"
            | "container"
    )
}

/// The pure derivation behind [`crate::runtime::Interpreter::bare_name_packages_syms`]: everything
/// it reads is in its two arguments, which is what makes the memo need no
/// invalidation.
fn compute_bare_name_packages(
    cur_sym: Symbol,
    lexical_sym: Option<Symbol>,
) -> crate::runtime::BareNamePackages {
    let global = crate::symbol::wk::global_package();
    let cur = cur_sym.as_str();
    if cur_sym == global {
        return match lexical_sym {
            // A role method composed into a GLOBAL class runs with
            // `cur` = GLOBAL; its lexical package still sits inside the
            // module that declared the role, whose subs stay reachable.
            Some(sym) if sym != global => {
                let base = sym.as_str();
                let base = Symbol::intern(base.split('[').next().unwrap_or(base));
                let mut out = vec![sym];
                for anc in crate::qualified::package_ancestors(base).skip(1) {
                    if !crate::qualified::is_global_package(anc) && !out.contains(&anc) {
                        out.push(anc);
                    }
                }
                out.push(cur_sym);
                out.into()
            }
            _ => vec![cur_sym].into(),
        };
    }
    // A `state`-variable scope key is not a package at all; treat it as
    // GLOBAL-only rather than walking its mangled segments.
    if cur.starts_with("__state_") {
        return vec![cur_sym, global].into();
    }
    // A mangled sub/closure scope (`Pkg::&name/2`, `Pkg::&<closure>/7`)
    // carries its real package as the part before `::&`. Walk outwards from
    // that, not from the mangled key.
    let head = cur.split("::&").next().unwrap_or("");
    // A parameterised role's current-package spelling carries its type
    // argument in brackets (`Bar::Holder[Bar::Comparable]`), and that
    // argument can itself be a namespaced type name with its own `::`
    // (`Algorithm::MinMaxHeap[Algorithm::MinMaxHeap::Comparable]`).
    // Walking outward with a plain `rsplit_once("::")` would then split
    // *inside* the bracket instead of at the real enclosing-package
    // boundary, producing garbage segments and never yielding the
    // role's own bare name (`Bar::Holder`) as a search package -- so a
    // bare routine imported into the role's file (a custom `infix:<...>`
    // operator, say) became unreachable from the role's own methods the
    // moment it was instantiated with a `::`-qualified type argument.
    // The bracket is a type argument, never a nested package, so the
    // walk must start from the part before the first `[`.
    let head = head.split('[').next().unwrap_or(head);
    let mut out = vec![cur_sym];
    if let Some(sym) = lexical_sym
        && sym != global
        && !out.contains(&sym)
    {
        out.push(sym);
    }
    for probe in crate::qualified::package_ancestors(Symbol::intern(head)) {
        if probe == global {
            break;
        }
        if probe != cur_sym {
            out.push(probe);
        }
    }
    // The routine's own lexical package encloses it just as `cur` does. A
    // method of a role mixed into a value runs under the mixin's synthetic
    // name (`Any+{R::W}`), whose outward walk never reaches the role's
    // enclosing package `R`, so the lexical package's ancestors are the
    // only way a `multi sub` declared in `R`'s body stays reachable.
    if let Some(pkg) = lexical_sym.map(|s| s.as_str()) {
        let base = Symbol::intern(pkg.split('[').next().unwrap_or(pkg));
        for sym in crate::qualified::package_ancestors(base).skip(1) {
            if !crate::qualified::is_global_package(sym) && !out.contains(&sym) {
                out.push(sym);
            }
        }
    }
    out.push(global);
    out.into()
}

/// RAII guard returned by [`Interpreter::enter_package_guarded_sym`]. Restores
/// `current_package` on drop, including on a Rust panic unwind.
///
/// `current_package_sym` is interior-mutable (an `Arc<AtomicU32>`, the same
/// handle [`Interpreter::set_current_package_shared_sym`] uses), so this guard
/// just holds a cloned `Arc` and writes through it on drop -- no
/// `&mut Interpreter` borrow is needed, so it stays fully safe (no raw
/// pointers) even though it is typically constructed deep inside a large
/// `&mut self` dispatch function and lives across many further `self.*`
/// calls before being dropped. The package is a `Symbol` id, so saving and
/// restoring it allocates nothing.
pub(crate) struct CurrentPackageGuard {
    pkg_sym: std::sync::Arc<std::sync::atomic::AtomicU32>,
    saved_sym_id: u32,
}

impl Drop for CurrentPackageGuard {
    fn drop(&mut self) {
        self.pkg_sym
            .store(self.saved_sym_id, std::sync::atomic::Ordering::Relaxed);
    }
}

/// What [`Interpreter::enter_gather_scope`] changed, for
/// [`Interpreter::leave_gather_scope`] to put back.
pub(crate) struct GatherScope {
    package: Option<Symbol>,
    fixtures_mark: Option<usize>,
}

impl crate::runtime::async_state::AsyncState {
    pub(crate) fn gather_items_len(&self) -> usize {
        self.gathers.len()
    }

    /// Start collecting for a pull of `list` that wants `limit` items; `items`
    /// are those it already has.
    /// `handlers` counts the CONTROL handlers active around the pull, which
    /// `puller` runs.
    // Cost: O(1).
    pub(crate) fn open_gather(
        &mut self,
        list: &crate::value::LazyList,
        items: Vec<Value>,
        limit: Option<usize>,
        handlers: usize,
        puller: GatherPuller,
    ) {
        let reads_values = std::mem::take(&mut self.next_gather_reads_values);
        self.gathers.push(GatherCollector {
            reads_values,
            items,
            limit,
            loop_values: list.origin.as_ref().is_some_and(|origin| origin.loop_values),
            handlers,
            puller,
        });
    }

    /// End the collector at `depth` (and any left above it) and hand back its
    /// items and its puller. A `take` that passed a loop's sequence by may have filled the
    /// pull of the gather around it, which could not suspend in the middle of
    /// this one: it does at its next opportunity.
    // Cost: O(1), plus the collectors left above `depth`.
    pub(crate) fn close_gather(&mut self, depth: usize) -> (Vec<Value>, Option<GatherPuller>) {
        self.gathers.truncate(depth + 1);
        let Some(closed) = self.gathers.pop() else {
            return (Vec::new(), None);
        };
        if closed.loop_values && self.gathers.last().is_some_and(GatherCollector::limit_reached) {
            self.gather_suspend_pending = true;
        }
        (closed.items, Some(closed.puller))
    }

    /// The innermost collector a `take` goes to.
    // Cost: O(d), d = loop sequences being pulled inside the innermost gather.
    pub(crate) fn taking_gather(&self) -> Option<&GatherCollector> {
        self.gathers.iter().rfind(|gather| !gather.loop_values)
    }

    /// The take collector at `depth` on the gather-items stack.
    pub(crate) fn gather_items_at(&self, depth: usize) -> Option<&[Value]> {
        self.gathers.get(depth).map(|gather| gather.items.as_slice())
    }

    pub(crate) fn current_gather_items(&self) -> Vec<Value> {
        self.gathers
            .last()
            .map(|gather| gather.items.clone())
            .unwrap_or_default()
    }

    /// The next routine-invocation id (see `RoutineFrame::invocation_id`), taken
    /// from this interpreter's claimed block. Refills from the process-global
    /// block allocator only when the block runs out.
    #[inline]
    pub(crate) fn take_invocation_id(&mut self) -> u64 {
        if self.next_invocation_id == self.invocation_id_block_end {
            let base = crate::runtime::claim_invocation_id_block();
            self.next_invocation_id = base;
            self.invocation_id_block_end = base + crate::runtime::INVOCATION_ID_BLOCK;
        }
        let id = self.next_invocation_id;
        self.next_invocation_id += 1;
        id
    }
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    fn clear_fn_resolution_memos(&mut self) {
        // Drop the generation-tagged memos outright. Retiring them by version
        // movement would not be enough here: the functions map may well be
        // about to travel back to a version these entries are tagged with (a
        // scope restore reinstalls a map this program has already run under),
        // and the change being announced would then be undone for the caches
        // but not for the interpreter -- a wrapped routine answering with its
        // pre-wrap resolution. Emptying them has no such failure mode.
        self.fn_resolve_cache.clear();
        self.plain_fn_resolve_memo.clear();
        self.wrap_probe_def_memo.clear();
        self.multi_compiled_key_cache.clear();
        self.multi_candidates_cache.clear();
        self.declared_fn_cache.clear();
        self.multi_fn_cache.clear();
        self.func_multi_resolve_cache.clear();
        self.func_multi_type_cacheable.clear();
        self.func_multi_argkey_cacheable.clear();
        self.multi_light_cache.clear();
        self.multi_plan_light_cache.clear();
        self.multi_plan_light_refused.clear();
        self.bare_multi_plan_cache.clear();
        self.core_infix_wins_cache.clear();
        self.light_call_cache.clear();
        self.pos_light_call_cache.clear();
        self.routine_references.clear();
        self.otf_call_cache.clear();
    }
}

impl crate::runtime::module_state::ModuleState {
    // Cost: O(u), u = EVAL unit parents between `start` and a module unit.
    fn lexical_package_walk(&self, def_file: Option<Symbol>, start: Symbol) -> Option<Symbol> {
        let mut unit = start;
        loop {
            if let Some(package) = self.world.unit_module_packages.read().get(&unit) {
                return Some(*package);
            }
            let Some(parent) = crate::runtime::eval_unit_parent(unit) else {
                break;
            };
            unit = parent;
        }
        def_file.and_then(|file| self.world.module_source_packages.read().get(&file).copied())
    }
}


impl crate::runtime::module_state::ModuleState {
    /// [`crate::runtime::Interpreter::lexical_package_for_frame`] of a frame with no file, as if
    /// `unit` were the running unit: what that frame's push would record once
    /// the frames below it have switched to `unit` (ADR-8673 D1's deferred
    /// TRIR entries).
    // Cost: O(u), u = EVAL unit parents between `unit` and a module unit.
    pub(crate) fn lexical_package_in_unit(&self, unit: Symbol) -> Option<Symbol> {
        if self.world.unit_module_packages.read().is_empty()
            && self.world.module_source_packages.read().is_empty()
        {
            return None;
        }
        self.lexical_package_walk(None, unit)
    }
}

/// `take` of a Slip flattens it into the gather (`take Empty` / `take
/// slip(1,2)` add zero / two elements); every other value, a List or Seq too,
/// is one element.
// Cost: O(1) amortized, O(k) for a Slip of k elements.
fn push_taken(items: &mut Vec<Value>, val: Value) {
    if let ValueView::Slip(elems) = val.view() {
        items.extend(elems.iter().cloned());
    } else {
        items.push(val);
    }
}

#[cfg(test)]
mod call_site_file_tests {
    use super::*;
    use crate::runtime::Interpreter;

    fn frame(name: &str, def_file: Option<Symbol>, is_block: bool) -> super::super::RoutineFrame {
        super::super::RoutineFrame {
            package: crate::sym!("Module"),
            lexical_package: None,
            name: Symbol::intern(name),
            line: Some(1),
            file: None,
            is_method: false,
            is_submethod: false,
            is_block,
            is_inlined_block: false,
            is_hidden_from_backtrace: false,
            def_file,
            invocation_id: 1,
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

    /// The call site of a routine invoked from inside a `use`d module's own
    /// body is that module's file -- not the dynamically-scoped `?FILE`,
    /// which has already reverted to whatever script `use`d the module by
    /// the time one of the module's OWN routines calls another (#8743).
    /// `executing_source_file_sym` is what every `push_*_routine_with_location`
    /// call site now uses instead of `current_source_file_sym` for exactly
    /// this reason.
    #[test]
    fn call_site_is_the_lexical_file_of_the_calling_routine() {
        let mut interp = Interpreter::new();
        let module = crate::sym!("Module.rakumod");
        interp
            .routine_stack
            .push(frame("outer", Some(module), false));
        assert_eq!(interp.executing_source_file_sym(), Some(module));
    }

    /// A block frame with no `def_file` of its own (an inlined bare block)
    /// belongs to whichever routine lexically encloses it, so a call made
    /// from inside it is still attributed to that routine's file.
    #[test]
    fn an_inlined_block_inherits_its_enclosing_routines_file() {
        let mut interp = Interpreter::new();
        let module = crate::sym!("Module.rakumod");
        interp
            .routine_stack
            .push(frame("outer", Some(module), false));
        interp.routine_stack.push(frame("", None, true));
        assert_eq!(interp.executing_source_file_sym(), Some(module));
    }

    /// With no enclosing routine at all, the call site is whatever mainline
    /// is currently running -- exactly what the dynamically-scoped `?FILE`
    /// tracks correctly (module loading scopes it for the duration of that
    /// module's own mainline), so the walk falls back to it.
    #[test]
    fn with_no_enclosing_routine_the_call_site_is_the_running_mainline() {
        let interp = Interpreter::new();
        assert!(interp.routine_stack().is_empty());
        assert_eq!(
            interp.executing_source_file_sym(),
            interp.current_source_file_sym()
        );
    }
}
