//! The TRIR frame stack — ADR-0110 §3.3's half of "static call linkage".
//!
//! Stage 1 gave each invocation its own pooled buffers, which was enough
//! because a Stage 1 body could not call anything. Once it can, three things
//! change at once and all three are this module's subject:
//!
//! - **Frames must nest.** A callee's slots have to sit above the caller's in
//!   one contiguous region, exactly as [`crate::runtime::locals::Locals`] does
//!   for the untyped frames (ADR-0077).
//! - **A native `is rw` parameter becomes a reference**, not a copy in and
//!   out. It holds the ABSOLUTE index of the slot it aliases, so a callee's
//!   write lands in the caller's own slot — MoarVM's `getlexref_i`, and the
//!   only shape that stays correct when the callee itself passes the
//!   parameter on. An index rather than a pointer because pushing a frame may
//!   reallocate.
//! - **The collector must see the boxed halves.** A generic call inside a
//!   TRIR body can reach a safepoint, so anything reachable only from a TRIR
//!   frame has to be a root.

use crate::value::Value;

/// All live TRIR frames' slots, plus the two operand stacks.
///
/// The native halves (`nl`, `ns`) hold raw `i64`/`f64`-as-bits and no
/// references at all, so the collector never has to visit them and a frame
/// teardown is a `truncate`. The boxed halves (`ol`, `os`, `outers`) hold
/// `Value`s and ARE visited (`gc_roots.rs`).
#[derive(Debug, Default)]
pub(crate) struct TrStacks {
    /// Native frame slots, oldest frame first.
    pub(crate) nl: Vec<i64>,
    /// Native operand stack.
    pub(crate) ns: Vec<i64>,
    /// Boxed frame slots, oldest frame first.
    pub(crate) ol: Vec<Value>,
    /// Boxed operand stack.
    pub(crate) os: Vec<Value>,
    /// Each live frame's free variables, oldest frame first. A slot is
    /// `None` until the body first reads it (`outers.rs`, #19665): a seed
    /// from the binding cache loads nothing, so a variable the call never
    /// reads costs no clone and no release. `None` is the `Value` niche, so
    /// a slot is still one word.
    pub(crate) outers: Vec<Option<Value>>,
    /// Where each region of empty `outers` slots loads from: the bindings
    /// the seed found current, oldest region first. A region seeded eagerly
    /// has no entry, since none of its slots is ever empty.
    pub(crate) outer_srcs: Vec<OuterSrc>,
    /// A spare, empty argument vector for the generic `nqp::` op
    /// (`TrOp::NqpOpGen`). Never holds a value outside that one call.
    pub(crate) nqp_args: Vec<Value>,
    /// `CallGen` sites linked to the TRIR routine they reach (ADR-0112 Step
    /// 1, `gen_link.rs`).
    pub(crate) gen_links: super::gen_link::GenLinks,
    /// The last string an `OrdAt*` op read, with its grapheme index. A scanner
    /// reads one text over and over, and this answers that without the
    /// thread-local index cache's lookup (`grapheme_index::index_of_arc`).
    /// Holding the `Arc` keeps its pointer from being reused, so a pointer
    /// match is identity. Dropped when the outermost TRIR frame returns.
    pub(crate) str_memo: StrMemo,
    /// The routine-stack entries of inner TRIR calls, pushed only once
    /// something can observe them (ADR-8673 D1, `lazy_frames.rs`).
    pub(crate) lazy: super::lazy_frames::LazyFrames,
    /// The inlined callees running now (ADR-8673 D2, `inline_exec.rs`).
    pub(crate) inline: super::inline_exec::InlineRegions,
    /// Frame-lexical routines' free-variable bindings, per declaring
    /// activation, innermost activation last ([`TrFrame::activation`]).
    pub(crate) lex_memo: Vec<LexMemo>,
    /// The last activation id handed out.
    pub(crate) next_activation: u32,
    /// A frame-lexical TRIR frame's activation, handed to the sibling it
    /// calls through the frame-lexical door (`call_frame_lexical_target`);
    /// taken by that door at once.
    pub(crate) pending_activation: Option<u32>,
}

/// See [`TrStacks::outer_srcs`].
#[derive(Debug)]
pub(crate) struct OuterSrc {
    /// The region's first slot in [`TrStacks::outers`].
    pub(crate) base: u32,
    /// The region's bindings, shared with `trir_outer_cache`.
    pub(crate) bindings: std::sync::Arc<[Value]>,
}

/// See [`TrStacks::str_memo`].
pub(crate) type StrMemo = Option<(
    std::sync::Arc<crate::value::StrBody>,
    std::sync::Arc<crate::builtins::grapheme_index::GraphemeIndex>,
)>;

/// One frame's bases into [`TrStacks`].
#[derive(Debug, Clone, Copy)]
pub(crate) struct TrFrame {
    pub(crate) nbase: u32,
    pub(crate) obase: u32,
    pub(crate) outer_base: u32,
    /// Heights of the two operand stacks on entry, so an abnormal exit (a
    /// `Bail`, an error out of a generic call) can restore them.
    pub(crate) ns_mark: u32,
    pub(crate) os_mark: u32,
    /// Whether this frame runs a frame-lexical routine (ADR-0113) entered
    /// through its lexical call: its free variables are its declaring
    /// activation's, which the by-name resolution may not answer (a
    /// same-named program-scope routine sharing the body has its own), so
    /// they are seeded from that activation's aliases instead
    /// (`trir::outers`).
    pub(crate) frame_lexical: bool,
    /// The declaring activation a frame-lexical frame runs in, as an id
    /// that names it for the life of the frame that first entered it (0: no
    /// activation). A frame-lexical sibling called from this frame by bare
    /// name runs in the same activation, so it inherits the id, and the
    /// bindings its free variables resolve to are memoized under it
    /// ([`TrStacks::lex_memo`]).
    pub(crate) activation: u32,
    /// `lex_memo`'s length when this frame opened [`Self::activation`], or
    /// `u32::MAX` when it inherited it: closing the frame drops the
    /// activation's memo entries.
    pub(crate) lex_memo_mark: u32,
}

/// One frame-lexical routine's free-variable bindings, resolved in one
/// declaring activation (see [`TrFrame::activation`]).
#[derive(Debug)]
pub(crate) struct LexMemo {
    pub(crate) activation: u32,
    pub(crate) chunk: u64,
    /// `Interpreter::trir_outer_cache_gen` when resolved: a compunit or
    /// package lexical added since may change what a name resolves to.
    pub(crate) generation: u64,
    pub(crate) bindings: std::sync::Arc<[Value]>,
}

impl TrStacks {
    /// Make `frame` a frame-lexical frame: in `inherited`'s activation when
    /// the caller is a frame-lexical frame of it, else in a fresh one this
    /// frame owns.
    // Cost: O(1).
    pub(crate) fn enter_activation(&mut self, frame: &mut TrFrame, inherited: Option<u32>) {
        frame.frame_lexical = true;
        match inherited.filter(|a| *a != 0) {
            Some(a) => frame.activation = a,
            None => {
                self.next_activation = self.next_activation.checked_add(1).unwrap_or(1);
                frame.activation = self.next_activation;
                frame.lex_memo_mark = self.lex_memo.len() as u32;
            }
        }
    }

    /// The memoized bindings of `chunk`'s free variables in `activation`.
    // Cost: O(m), m = memo entries (a handful of routines per activation).
    pub(crate) fn lex_memo_get(
        &self,
        activation: u32,
        chunk: u64,
        generation: u64,
    ) -> Option<std::sync::Arc<[Value]>> {
        if activation == 0 {
            return None;
        }
        self.lex_memo
            .iter()
            .rev()
            .find(|m| m.activation == activation && m.chunk == chunk && m.generation == generation)
            .map(|m| m.bindings.clone())
    }

    /// Open a frame of `n_native` zeroed native slots and `n_obj` `Nil` boxed
    /// slots on top of the stacks.
    pub(crate) fn push_frame(&mut self, n_native: u16, n_obj: u16) -> TrFrame {
        let frame = TrFrame {
            nbase: self.nl.len() as u32,
            obase: self.ol.len() as u32,
            outer_base: self.outers.len() as u32,
            ns_mark: self.ns.len() as u32,
            os_mark: self.os.len() as u32,
            frame_lexical: false,
            activation: 0,
            lex_memo_mark: u32::MAX,
        };
        self.nl.resize(self.nl.len() + n_native as usize, 0);
        if n_obj > 0 {
            self.ol.resize(self.ol.len() + n_obj as usize, Value::NIL);
        }
        frame
    }

    /// Drop everything `frame` opened, including anything its body left on
    /// either operand stack.
    pub(crate) fn pop_frame(&mut self, frame: TrFrame) {
        self.nl.truncate(frame.nbase as usize);
        // The boxed stacks are truncated only when there is something to
        // drop: `Vec<Value>::truncate` is an out-of-line call that walks the
        // tail, and a frame often leaves its operand and free-variable
        // stacks exactly as it found them.
        drop_above(&mut self.ol, frame.obase as usize);
        self.truncate_outers(frame.outer_base as usize);
        self.ns.truncate(frame.ns_mark as usize);
        drop_above(&mut self.os, frame.os_mark as usize);
        if frame.lex_memo_mark != u32::MAX {
            self.lex_memo.truncate(frame.lex_memo_mark as usize);
        }
        if frame.nbase == 0 && frame.obase == 0 {
            // The outermost frame is gone: do not keep its text alive.
            self.str_memo = None;
        }
    }

    /// Every `Value` any live TRIR frame can reach. GC roots visit this.
    pub(crate) fn boxed_slots(&self) -> impl Iterator<Item = &Value> {
        self.ol
            .iter()
            .chain(self.os.iter())
            .chain(self.outers.iter().flatten())
    }

    /// Open a region of free-variable slots that load on first read from
    /// `bindings`, which the binding cache answered as current.
    // Cost: O(f), f = free variables (one empty word each).
    #[inline]
    pub(crate) fn seed_lazy(&mut self, bindings: &std::sync::Arc<[Value]>) {
        let base = self.outers.len();
        self.outer_srcs.push(OuterSrc {
            base: base as u32,
            bindings: bindings.clone(),
        });
        // A plain push loop: `resize` is an out-of-line generic call that
        // costs more than the few empty words it writes.
        for _ in 0..bindings.len() {
            self.outers.push(None);
        }
    }

    /// Point the lazy region starting at `base`, if there is one, at
    /// `bindings`, the cache's current ones.
    // Cost: O(r), r = free-variable regions above it (usually 0).
    #[inline]
    pub(crate) fn refresh_outer_src(&mut self, base: usize, bindings: &std::sync::Arc<[Value]>) {
        let src = self
            .outer_srcs
            .iter_mut()
            .rev()
            .take_while(|s| s.base as usize >= base)
            .find(|s| s.base as usize == base);
        if let Some(src) = src
            && !std::sync::Arc::ptr_eq(&src.bindings, bindings)
        {
            src.bindings = bindings.clone();
        }
    }

    /// The bindings of the lazy free-variable region starting at `base`, if
    /// there is one.
    // Cost: O(r), r = free-variable regions above it (usually 0).
    #[inline]
    pub(crate) fn outer_src_at(&self, base: usize) -> Option<std::sync::Arc<[Value]>> {
        self.outer_srcs
            .iter()
            .rev()
            .take_while(|s| s.base as usize >= base)
            .find(|s| s.base as usize == base)
            .map(|s| s.bindings.clone())
    }

    /// Re-check the loaded slots of the free-variable region at `base`
    /// against the region's own bindings (see [`refresh_outer_slots`]),
    /// answering whether there is such a region.
    // Cost: O(r + f), r = regions above it (usually 0), f = its free
    // variables.
    #[inline]
    pub(crate) fn refresh_own_region(&mut self, base: usize) -> bool {
        let Some(src) = self
            .outer_srcs
            .iter()
            .rev()
            .take_while(|s| s.base as usize >= base)
            .find(|s| s.base as usize == base)
        else {
            return false;
        };
        refresh_outer_slots(&mut self.outers, base, &src.bindings);
        true
    }

    /// Drop the free-variable slots from `len` up, with their regions'
    /// sources.
    // Cost: O(k), k = slots and regions dropped.
    #[inline]
    pub(crate) fn truncate_outers(&mut self, len: usize) {
        // Popped one by one: most slots are empty or few, and
        // `Vec::truncate` is an out-of-line call that walks the tail anyway.
        while self.outers.len() > len {
            self.outers.pop();
        }
        while self
            .outer_srcs
            .last()
            .is_some_and(|s| s.base as usize >= len)
        {
            self.outer_srcs.pop();
        }
    }

    /// Make sure absolute free-variable slot `abs` is loaded; [`Self::outer`]
    /// then reads it.
    // Cost: O(1) when loaded; else `load_outer`'s.
    #[inline(always)]
    pub(crate) fn ensure_outer(&mut self, abs: usize) {
        if self.outers[abs].is_none() {
            self.load_outer(abs);
        }
    }

    /// Load an empty slot: its first read since the seed (or a reseed) left
    /// it empty. The binding is the one the seed found current, so a cell
    /// reads what it holds now and a bound value is the one bound then --
    /// what an eager seed would have read, as no call has run since (a call
    /// reseeds).
    // Cost: O(r), r = free-variable regions above the slot's (usually 0).
    #[inline(never)]
    fn load_outer(&mut self, abs: usize) {
        let v = self
            .outer_srcs
            .iter()
            .rev()
            .find(|s| s.base as usize <= abs)
            .and_then(|s| s.bindings.get(abs - s.base as usize))
            .map(|binding| {
                let mut v = super::entry::deref_cell(binding);
                // A variable bound to an element that is not there reads as
                // the default of its container.
                v.read_missing_element();
                v
            });
        debug_assert!(v.is_some(), "an empty TRIR free-variable slot has a source");
        self.outers[abs] = Some(v.unwrap_or(Value::NIL));
    }

    /// The loaded free variable in absolute slot `abs`. A reader first makes
    /// sure it is loaded (`Interpreter::trir_ensure_outer`).
    // Cost: O(1).
    #[inline(always)]
    pub(crate) fn outer(&self, abs: usize) -> &Value {
        // Always loaded by then; an empty slot would read as `Nil` rather
        // than panic.
        self.outers[abs]
            .as_ref()
            .unwrap_or(&crate::value::NIL_VALUE)
    }
}

/// Truncate `v` to `len` when it is longer.
// Cost: O(k), k = values dropped.
#[inline]
fn drop_above<T>(v: &mut Vec<T>, len: usize) {
    if v.len() > len {
        v.truncate(len);
    }
}

/// Bring the loaded slots of the free-variable region at `base` up to date
/// with `bindings`.
///
/// Most calls write none of the free variables, so a slot usually still
/// holds what its binding holds: leave it, rather than clone the same word
/// again and release the copy it replaces (#19537). Asking a cell is one
/// atomic load in the common case (`value::cell_bound`). A slot not read yet
/// stays empty: its first read loads the binding as it is then.
// Cost: O(f), f = the region's free variables.
#[inline]
pub(crate) fn refresh_outer_slots(outers: &mut [Option<Value>], base: usize, bindings: &[Value]) {
    for (slot, v) in outers[base..].iter_mut().zip(bindings) {
        let Some(slot) = slot else {
            continue;
        };
        match v.as_container_ref() {
            Some(cell) => {
                if !cell.holds_binding(slot) {
                    *slot = cell.load();
                    slot.read_missing_element();
                }
            }
            None => {
                if !v.same_binding(slot) {
                    *slot = v.clone();
                }
            }
        }
    }
}
