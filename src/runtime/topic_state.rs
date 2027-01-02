//! The `topic` subsystem of ADR-10779: the bookkeeping around `$_` and the
//! constructs that bind it -- the topic's source variable and container (so a
//! write to `$_` reaches what it aliases), the save stacks `given`/`for`
//! push and pop, `when`'s matched flag, the smartmatch-RHS context flags, the
//! pointy-block captures of `given`, and the per-loop name scopes.

use super::*;

/// The names a loop body (or branch body) declares with `my`, plus the readonly
/// mark each carried when the body first declared it.
///
/// `readonly_vars` is keyed by bare name, so a `my $x := value` in the body
/// marks `x` readonly for an enclosing `my $x` too. On scope exit
/// `pop_loop_local_scope` puts `prior_marks` back: a name the enclosing scope
/// already had readonly (a bound literal, a parameter) is readonly again, any
/// other is writable. Derefs to the plain name set every other consumer reads.
#[derive(Default)]
pub(crate) struct LoopLocals {
    names: NameSet,
    /// The mark of each declared name before its first declaration. A
    /// declaration that touches no mark (a plain `my $x` whose slot is its only
    /// home, of a name nothing marked) is left out.
    pub(crate) prior_marks: Vec<(Symbol, Option<crate::ast::ReadonlyKind>)>,
    /// The slot of the enclosing variable each declared name shadows, where
    /// the chunk has one: the only slot the scope's exit gives its value back
    /// to. The name's other slots are further enclosing variables.
    /// [`Self::NO_SLOT`]: the hidden variable is an enclosing routine's.
    pub(crate) shadowed_slots: Vec<(Symbol, u32)>,
    /// The declared names that hide a variable of no scope of this frame: at
    /// the scope's exit its env shows that one again.
    pub(crate) uncovers: Vec<Symbol>,
    /// Whether the scope opened inside a loop's condition
    /// (`while (do { for @a { my $x } })`): its own declarations are not the
    /// condition's, what follows it is.
    pub(crate) opened_in_condition: bool,
    /// `inline_slot_write_gen` at the scope's first declaration that hides a
    /// variable: what a handler wrote to a hidden slot after it is newer than
    /// the value the scope keeps.
    pub(crate) hides_since: Option<u64>,
}

impl LoopLocals {
    /// The "slot" of a hidden variable that has none in the running chunk.
    pub(crate) const NO_SLOT: u32 = u32::MAX;

    /// Record the mark `kind` that `name` carried before this scope declared
    /// it; only the first record of a name counts.
    // Cost: O(m), m = names recorded in this scope.
    pub(crate) fn note_prior_mark(&mut self, name: Symbol, kind: Option<crate::ast::ReadonlyKind>) {
        if self.prior_marks.iter().all(|(n, _)| *n != name) {
            self.prior_marks.push((name, kind));
        }
    }
}

impl std::ops::Deref for LoopLocals {
    type Target = NameSet;
    fn deref(&self) -> &NameSet {
        &self.names
    }
}

impl std::ops::DerefMut for LoopLocals {
    fn deref_mut(&mut self) -> &mut NameSet {
        &mut self.names
    }
}

/// An open block in value position and what its declarations hide. It opens no
/// scope of `block_declared_vars`: see `CompiledCode::hiding_locals`.
pub(crate) struct ValueBlock {
    /// The address of the code the block stands in.
    pub(crate) code: usize,
    /// The depth of the routine stack at the block.
    pub(crate) depth: usize,
    /// The declared names that hide a variable of a scope around the code.
    pub(crate) hiding: Vec<Symbol>,
    /// Those of them that a statement block around this one lists as its own
    /// until this one ends.
    pub(crate) lent: Vec<Symbol>,
}

#[derive(Default)]
pub(crate) struct TopicState {
    /// `Box<Cell<bool>>`-backed (not a plain `bool`, and not a bare `Cell`):
    /// read/written through the `when_matched()`/`set_when_matched()`
    /// accessors below AND directly by `vm_call_state_guard::WhenMatchedGuard`,
    /// whose `Drop` impl restores it via a raw pointer into this separate heap
    /// allocation -- immune to Stacked Borrows retags of `Interpreter`'s own
    /// memory from `&mut self` calls made after the guard was constructed
    /// (see that module's doc comment for why a bare `Cell` field is not
    /// enough).
    pub(crate) when_matched: Box<Cell<bool>>,
    pub(crate) in_smartmatch_rhs: bool,
    /// The next `DoGivenExpr` or `GivenEnter` op, and the op of its body it starts at: set by
    /// a frame that continues a specialized body stopped inside a `given`
    /// (`vm_spec_body_given`), and taken by that op.
    pub(crate) given_starts_at: Option<(usize, usize)>,
    /// The routine-stack depth when the innermost smartmatch started running its
    /// right side. An `s///`/`tr///` only acts as that smartmatch's RHS when it
    /// runs in the same routine: one inside a routine the RHS calls
    /// (`"a" ~~ g("b")` where `g` does `s/x// with $s`) is an ordinary statement.
    pub(crate) smartmatch_rhs_frame_depth: usize,
    pub(crate) transliterate_in_smartmatch: bool,
    pub(crate) substitution_in_smartmatch: bool,
    /// A non-destructive `S///` / `TR///` ran as the right side of a `~~`: the
    /// copy it made is the smartmatch's value, as for `s///` (never matched
    /// against the left side).
    pub(crate) copy_in_smartmatch: bool,
    /// How many regexes with a captured `$_` are being matched right now
    /// (`install_regex_closure_scope`). While non-zero, `$_` inside the regex
    /// is that captured topic, not the match subject.
    pub(crate) regex_topic_pinned: u32,
    pub(crate) last_topic_value: Option<Value>,
    pub(crate) topic_save_stack: Vec<Value>,
    /// Saved state for slot-backed given/with bodies executed in the enclosing
    /// bytecode range (ADR-19875). Restored in reverse order on ordinary exit
    /// or when a range propagates a control signal or exception.
    pub(crate) inline_given_scopes: Vec<crate::value::InlineGivenScope>,
    /// Current values for active pointy `given`/`with` bindings. Kept separately
    /// from `$_` so restoring the enclosing topic after the bind does not
    /// retarget the parameter's alias to the enclosing topic.
    pub(crate) given_pointy_topic_values: Vec<Value>,
    /// Saved `$_` + `topic_source_var` for a pointy-topic scope (`if COND -> $_`,
    /// `with COND -> $_`). The pointy binding introduces a FRESH lexical `$_`
    /// that shadows an enclosing `given`'s topic, so its writes must NOT flow
    /// back to the given's source variable — `EnterPointyTopic` saves + clears
    /// `topic_source_var` for the block, `ExitPointyTopic` restores it.
    pub(crate) topic_source_save_stack: Vec<(Value, crate::value::TopicSource)>,
    /// The named container the current topic/loop source came from
    /// (`TagContainerRef`), paired with its compile-time-baked local slot
    /// (§1.5; `None` = non-local or runtime-derived) and the frame that set
    /// it (`container_tag_frame`). The slot lets the
    /// for/given container writeback target the exact `locals` slot when
    /// shadow slots are active, instead of the by-name `position` search.
    /// The frame scopes the signal: the tag is always emitted immediately
    /// before the for/given op that consumes it, in the SAME frame, so
    /// consumers (`take_container_ref_for`) discard a tag whose frame does not
    /// match — a leftover from a callee frame
    /// (e.g. a module method's own `for @x` loop) would otherwise be mistaken
    /// for the caller's loop source and its slot would index the WRONG frame's
    /// locals (Text::CSV t/90_csv.t 507-508: `method CSV`'s `@in` tag, slot 28
    /// in the method frame, made the caller's untagged `for in () -> $in` loop
    /// write its items over the mainline's slot 28).
    /// The name is the interned constant the tag op carries, so setting the
    /// tag (once per `($x = ...)` expression) allocates nothing.
    pub(crate) container_ref_var: Option<(crate::symbol::Symbol, Option<u32>, (usize, usize))>,
    pub(crate) container_ref_reversed: bool,
    /// The value that the `:=` of an element in progress binds, when it is an
    /// element that does not exist: the store settles one bound to itself.
    pub(crate) bound_missing_element: Option<Value>,
    /// `Some` while an assignment through a method (`$o.x = v`) runs whose
    /// container is wanted: the one the last store went into, once known.
    pub(crate) assigned_container: Option<Option<Value>>,
    /// The right side of the hyper assignment whose operator just ran, and
    /// whether that is a plain `»=»`. Taken by the op that stores the result.
    pub(crate) hyper_assigned: Option<(Value, bool)>,
    pub(crate) topic_source_var: Option<String>,
    /// The name of the container the current topic is an element of (`@a` in
    /// `@a.map({ .Str })`), for the "Use of uninitialized value" warnings
    /// alone. Scoped with `topic_source_var` (see `take_topic_source`), which is
    /// also a write-back target and so stays empty for these topics.
    pub(crate) topic_owner: Option<std::sync::Arc<str>>,
    /// The `.map` callback being run, by the address of its compiled body,
    /// when whoever reads the map copies the value out of each Pair it gets
    /// and drops the Pair (`MapGrepPlanSlot::pair_values_copied`); 0 otherwise.
    /// Scoped with `topic_source_var`, so a call the callback makes starts
    /// without it.
    pub(crate) copied_pair_body: usize,
    /// The element a `.map` block bound to `$_` by value, for a body that
    /// captures the topic's container (`Interpreter::capture_topic_element`).
    /// Scoped with `topic_source_var`.
    pub(crate) topic_element: Option<crate::value::TopicElement>,
    /// Whether the body bound `$_` away from that element (`$_ := $x`): what
    /// it assigns to `$_` from there on is not the element's.
    pub(crate) element_rebound: bool,
    /// Active given/with bodies. Rebinding metadata below belongs only to
    /// these scopes, not an unrelated block's use of `$_`.
    pub(crate) given_topic_depth: u32,
    /// Whether the current given/with body rebound `$_` away from its entry
    /// binding. An element source must skip its deferred writeback then.
    pub(crate) given_topic_rebound: bool,
    /// The `@`/`%` source variable when `$_` is a whole-container topic
    /// (`given @a` / `with %h`), where `$_` aliases the entire container. A `.=`
    /// metaop on the topic (`TopicDotAssign`) writes the reassigned `$_` straight
    /// through to this source with container-assignment coercion. Distinct from
    /// `topic_source_var`, which a `for @a` element loop also sets but where `$_`
    /// is a single element (handled by the per-element writeback, not this).
    pub(crate) topic_container_source: Option<String>,
    pub(crate) element_source: Option<(String, Vec<(Value, bool)>)>,
    /// The element's own container, set beside `element_source` when the
    /// element has a declared type or does not exist yet: the topicalizer binds
    /// `$_` to it and needs no writeback.
    pub(crate) element_topic_cell: Option<Value>,
    pub(crate) quanthash_bind_params: Vec<String>,
    /// Deferred restore of a single named for-loop param's prior binding, applied
    /// by `RestoreForParam` after the loop's LAST/post phasers.
    pub(crate) for_param_restore_stack: Vec<ForParamRestore>,
    /// Local-frame slot indices of `given`/`with` pointy-topic parameters
    /// (`given EXPR -> $v {...}`) currently mid-writeback: the enclosing
    /// `Given`/`With` op still needs the slot's final value after its body
    /// finishes. The pointy param's own `VarDecl` makes
    /// `exec_block_local_scope_op` treat it as an ordinary vanishing
    /// block-local `my`, Nil-ing its slot on block exit (and, when the name
    /// shadows an outer variable, `pop_loop_local_scope` may instead
    /// overwrite the slot with the outer binding's restored value) — both of
    /// which run BEFORE the enclosing op's writeback can read it, and a
    /// scalar pointy param's live value has NO other home by then (a plain
    /// scalar lexical skips its env mirror under the `(B)` per-store
    /// env-write gate, see `docs/archive/lexical-scope-slot-campaign.md`). So
    /// `exec_block_local_scope_op` captures each protected slot's live value
    /// into `given_pointy_captured` unconditionally, right after body
    /// execution finishes and before either of those two exit paths can
    /// touch it.
    ///
    /// Keyed by exact SLOT index, not by name/symbol: two nested `given`s can
    /// bind the SAME name (`given $a -> $v { given $b -> $v {...} }`), each
    /// getting its own distinct compiled slot under shadow slots, and a
    /// pointy param can also shadow an outer variable of the same name
    /// (`given 5 -> $x {...}` inside `my $x = 1`) — slot identity is the only
    /// thing that disambiguates either case; name-based matching captured
    /// from (or reset) the wrong declaration's slot in both. `exec_given_op`
    /// determines its own pointy param's slot by peeking the compiled body
    /// for the first `SetLocalDecl`, which is always that param's own
    /// synthetic declaration (`pointy_topic_bind` always inserts it as the
    /// body's first statement) — found before any nested construct's own
    /// declarations, so it is unambiguous even under same-name nesting.
    pub(crate) given_pointy_capture_slots: Vec<usize>,
    /// Parallel stack to `given_pointy_capture_slots`: the captured final value for
    /// each active `given`/`with` pointy param's slot, filled in by
    /// `exec_block_local_scope_op` (`None` until then) and consumed by
    /// `exec_given_op`'s writeback.
    pub(crate) given_pointy_captured: Vec<Option<Value>>,
    pub(crate) loop_local_vars: ScopeStack<LoopLocals>,
    /// The `for` loop about to run iterates a value that holds no containers
    /// of its own (a List a routine returned, a Range, a Seq): an item without
    /// a cell is a bare value. Set and taken at the loop's entry.
    pub(crate) loop_source_is_values: bool,
    /// Names currently bound as for-loop parameters in this frame chain, one
    /// set per active loop (ADR-0023). Bare names (no `$` sigil), matching
    /// env keys. Consulted by `block_captured_scalars` only; never persisted.
    pub(crate) active_loop_param_names: ScopeStack<rustc_hash::FxHashSet<Symbol>>,
    /// Parallel to [`Self::active_loop_param_names`], for the parameters that
    /// **alias** rather than copy: the bare names the enclosing `for` loops
    /// currently bind as genuinely rw parameters (`is rw`, a `<->` block, a
    /// sigilless `\v`, a `.kv` value slot).
    ///
    /// An rw parameter is the source element's own container, so a closure over
    /// it reads *through* it and a later write to the element is visible
    /// (`for @a -> $x is rw, $y is rw { $c = -> { $x } }; @a[0] = 99; $c()` is
    /// `99`). `freeze_readonly_owned_captures` consults this to leave such a
    /// name alone: a MULTI-parameter loop binds through
    /// `build_for_bind_stmts`' declaration prefix, which registers the name as
    /// loop-local, and the freeze would otherwise deep-deref the element cell
    /// into a per-iteration snapshot. A single-parameter rw loop binds natively
    /// and never registers, so it was always right -- this is what makes the two
    /// forms agree.
    ///
    /// Runtime-scoped, not a per-`CompiledCode` name set: names are reused
    /// across the loops of one compilation unit, so a compile-time set would let
    /// one loop's `is rw` exempt an unrelated later loop's same-named *non-rw*
    /// parameter (measured: `t/for-loop-element-alias.t`'s per-iteration
    /// identity rows).
    pub(crate) active_loop_rw_param_names: ScopeStack<rustc_hash::FxHashSet<String>>,
    /// Per loop-body scope: what each body-local `my` name must be restored to
    /// when the loop exits. `Some(v)` is a genuine shadow (re-expose the outer
    /// binding's value); `None` means the name did not exist before the loop, so
    /// the entry must be REMOVED — otherwise a body-local `my` outlives its block
    /// as an env key, which is how `HTTP::HPACK`'s Huffman-table `my int $i`
    /// stayed visible process-wide and was later merged over an unrelated frame's
    /// loop variable.
    pub(crate) loop_local_saved_env:
        ScopeStack<rustc_hash::FxHashMap<crate::symbol::Symbol, Option<Value>>>,
    pub(crate) loop_cond_active: bool,
    /// The blocks in value position (`do { }`) that are open, in every running
    /// call, of code with a local that hides an outer variable.
    pub(crate) value_blocks: Vec<ValueBlock>,
}

impl TopicState {
    /// The op the body of the `given` at op `ip` starts at: the next one,
    /// unless a stopped specialized body left another (`given_starts_at`).
    // Cost: O(1).
    pub(crate) fn given_start(&mut self, ip: usize) -> usize {
        match self.given_starts_at.take() {
            Some((at, from)) if at == ip => from,
            _ => ip + 1,
        }
    }

    /// A spawned thread starts with no topic binding, loop or `given` in
    /// progress (as `spawn_clone` did field by field).
    // Cost: O(1).
    pub(crate) fn fork_for_thread(&self) -> Self {
        Self::default()
    }

    /// Record that `$_` of the `.map` body `code` is bound to `element`, an
    /// array and an index into it. A loop binds one element of the same array
    /// after another, so only the index changes: a new handle on the array per
    /// element would offer it to the cycle collector each time.
    // Cost: O(1).
    pub(crate) fn set_topic_element(
        &mut self,
        element: Option<(&Value, usize)>,
        code: &crate::opcode::CompiledCode,
    ) {
        let code = std::ptr::from_ref(code) as usize;
        self.element_rebound = false;
        if let (Some(bound), Some((array, index))) = (&mut self.topic_element, element)
            && bound.code == code
            && bound.array.nanbox_bits() == array.nanbox_bits()
        {
            bound.index = index;
            return;
        }
        self.topic_element = element.map(|(array, index)| crate::value::TopicElement {
            array: array.clone(),
            index,
            code,
        });
    }

    /// The body bound `$_`, outside any `given` in it, to another container or
    /// value: it stands for no variable and no element any more.
    // Cost: O(1).
    pub(crate) fn note_topic_rebound(&mut self) {
        self.element_rebound |= self.topic_element.take().is_some();
        self.topic_source_var = None;
        self.topic_owner = None;
        self.topic_container_source = None;
    }

    /// Whether any `for` loop of the running call binds a parameter by name
    /// right now. A callee does not see its caller's loops (`ScopeStack`
    /// hides them).
    // Cost: O(l), l = loops of the running call that are executing.
    pub(crate) fn any_loop_param_active(&self) -> bool {
        self.active_loop_param_names
            .iter()
            .any(|names| !names.is_empty())
    }

    /// Whether a running `for` loop of this call binds `name` as a parameter
    /// by name.
    // Cost: O(l), l = loops of the running call that are executing.
    pub(crate) fn name_bound_by_loop_param(&self, name: &str) -> bool {
        // A name nothing interned is no loop's parameter.
        self.any_loop_param_active()
            && Symbol::lookup(name).is_some_and(|name| {
                self.active_loop_param_names
                    .iter()
                    .any(|names| names.contains(&name))
            })
    }
}

/// A named for-loop parameter's prior binding, saved when the loop starts and
/// restored once it is done (`RestoreForParam`, or at once on an abnormal
/// exit).
#[derive(Debug)]
pub(crate) struct ForParamRestore {
    pub(crate) name: Symbol,
    pub(crate) saved: Option<Value>,
    /// Whether `saved` came from this frame's own env tier. A value only the
    /// parent chain supplied (the caller's `$p`) is not this frame's to write
    /// back: restoring it as an own entry made it look like a write of this
    /// frame, and the frame merge carried it into the caller (#14671).
    pub(crate) saved_in_overlay: bool,
    /// `Some` when the loop param shares a compile-time local slot with an
    /// enclosing binding of the same bare name (`my \x = 10; for ... -> \x
    /// { }`), so the restore must write the saved value back through that slot
    /// too — otherwise a later `GetLocal` read of the outer name sees the
    /// loop's last iteration value.
    pub(crate) colliding_slot: Option<u32>,
    /// A placeholder parameter (`$^b`) also binds its bare alias (`$b`) for
    /// the body: the alias's prior binding, restored with the parameter's.
    /// Left bound, it replaced a captured outer `$b` for the rest of the
    /// enclosing closure, and a frame merge carried it into the caller (#13377).
    /// For a sigilless parameter, the readonly marker of a term it shadows.
    pub(crate) alias: Option<(Symbol, Option<Value>, bool)>,
}

/// The bare alias a placeholder loop parameter binds next to itself (`^b` →
/// `b`, `&^f` → `&f`), if `name` is one.
// Cost: O(|name|).
pub(crate) fn placeholder_alias(name: &str) -> Option<String> {
    if let Some(bare) = name.strip_prefix("&^") {
        Some(format!("&{bare}"))
    } else {
        name.strip_prefix('^').map(str::to_string)
    }
}
