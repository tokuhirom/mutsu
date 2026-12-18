# ADR-10779: `Interpreter` subsystems and traits for upward calls

- **Status**: Accepted (2026-10-03, by the maintainer); D3 partly superseded by [ADR-21711](21711-remaining-handoff-fields-end-state.md)
- **Issue**: [#10779](https://github.com/tokuhirom/mutsu/issues/10779)
- **Input**: [docs/interpreter-state-map.md](../interpreter-state-map.md) (phase 2),
  `make check-layer-deps` (phase 1)

## Context

`struct Interpreter` (`src/runtime/mod.rs`) has 438 fields. Its methods are spread over about 690
files under `src/runtime/`, `src/vm/` and `src/trir/`, and every method can read and write
every field. The lower layers (AST, parser, `Value`, `opcode`, `Env`, GC) also name the layers
above them. Together these make the module graph a mesh: no subsystem has an interface, and the
crate cannot be split.

Phase 1 of #10779 moved misplaced pure helpers down and added the `check-layer-deps` ratchet.
Over seven slices (#10809 … #11130) the upward references from the lower layers fell from 208
to 71. Phase 2 (#11141) mapped which files touch each field and grouped the fields into
subsystems. That analysis found:

- Only 12 fields are touched from 30 or more files (`env` 334 files, `registry` 184, `stack` 115,
  `locals` 91, ...). 53% of the fields are touched from at most 3 files.
- Every field falls into one of 15 subsystems. Apart from `frame` and `types`, they overlap
  little: excluding `frame`, `types` and `handoff`, no two subsystems share more than 39 files.
- 39 `pending_*`-style fields are not state at all. They are arguments that a caller sets and
  the callee takes (`set_pending_call_arg_sources` / `take_pending_call_arg_sources`).
- Co-occurrence clustering does not recover the subsystems, because accessor files link
  unrelated fields. The grouping has to be decided by meaning.

The remaining 71 upward references are the ones that a move cannot fix:

- **parser (24)**: mostly pure catalog lookups (`is_known_type_constraint`,
  `is_builtin_enum_value`, `CType::from_type_name`, `rakudo_declares_infix`,
  `validate_regex_structurally`, `source_has_no_precompilation`, ...), which can still move down.
  Two are essential: `run_slang_activation` and `probe_module_exports`. Both run user code at
  parse time, and both are instance-free: each spawns a thread with a fresh `Interpreter`.
- **value (14)**: the promise/await/wake path calls the worker pool (`submit`,
  `keeper_mark`, `defer_until_yield`), `vm_poll::poll` and the Supply serialize tickets.
  `seq_body` names `MapGrepPlanSlot`, and `SubData` names `vm::LightDefParam`.
- **gc (2)**: `stw` calls `worker_pool::enter_blocking`.
- **opcode (31)**: `CompiledCode` embeds compiler, VM and TRIR types (`LexScopeChain`,
  `CodeSnapshot`, `TrChunk`, `TrCallSite`, `ScalarParamBind`) and calls compiler scans while it
  is built.

## Decision

### D1. Target shape: `Interpreter` = the frame core plus one field per subsystem

`Interpreter` keeps the execution core (the `frame` subsystem: `env`, `stack`, `locals`,
`call_frames`, `routine_stack`, `current_code`, ...), because that is what the VM is. Each other
subsystem becomes its own type, which:

- owns its fields privately and exposes methods, as `OutputSink`, `TapState`, `IoHandleTable`,
  `Registry`, `RoutineStack`, `SharedStore`, `OnceStore`, `CurRepoState` and `MarkContextState`
  already do;
- receives the `Interpreter` methods that touch only its own state, as its own methods;
- states its thread policy (share, copy, or start fresh) in a `fork_for_thread(&self) -> Self`
  method next to its definition. `clone_for_thread`'s 438-field literal becomes one line per
  subsystem.

`Interpreter` then holds `self.caches`, `self.modules`, `self.dispatch` and so on. A method that
needs two subsystems stays on `Interpreter` and borrows the two fields separately.

### D2. The subsystems and their order

The 15 groups are the `SUBSYSTEMS` rules in `scripts/interp-field-matrix.py`. That script is the
source of truth for which field belongs where. A new field that matches no rule is reported as
unclassified and has to be placed deliberately. Extraction order, smallest and best bounded
first:

1. `guards` (4 fields), then `caches` (51 fields, 44 files; derived state already started fresh
   in a spawned thread, and mostly invalidated by `GenCache` generations: one
   `ResolutionCaches` type with a single invalidation entry point);
2. `regex`, `eval`, `threads`, `async`;
3. `io` (part of it already extracted), `control`, `topic`, `dispatch`, `lexicals`;
4. `module` (71 fields, the largest bounded one);
5. `types`: `registry` is already its own type. The question to settle when this step is
   reached is whether `current_package`/`current_package_sym` belong to `frame` (they are the
   running code's lexical package) or to `types`.

One subsystem per PR. A PR moves fields and methods without changing behavior.

### D3. `handoff` fields become explicit parameters, not a struct

The 39 `handoff` fields are removed one at a time: each set/take pair becomes a function
parameter or a return value along the call path that carries it. Collecting them in a
`HandoffState` struct is rejected (see Alternatives). This is also a correctness gain: a field
that is set and then not taken (an early return, an error path) leaks into the next call.

### D4. No new direct fields: a field-count ratchet

The number of direct fields of `Interpreter` may only fall. Concretely: a check (a `--check`
mode of `scripts/interp-field-matrix.py`, wired into `make checks` as
`make check-interp-fields`) fails when the count grows
or when a field matches no `SUBSYSTEMS` rule. New state goes into the subsystem type it belongs
to. This is what keeps the extraction from being undone by later features, as the
`check-layer-deps` ratchet does for module edges.

*Amendment (2026-10-03).* The baseline is a list of allowed field **names**, not a count, and it
is never rewritten. A count was one line that every extraction PR had to rewrite, so any two
PRs in flight (and every rebase of a stacked one) conflicted on it. `scripts/interp-fields-baseline.txt`
now holds the names the struct had when it was cut and is frozen; a PR that extracts a subsystem
allows its new holder field by adding its own file `scripts/interp-fields.d/<subsystem>.txt`.
A field allowed by neither fails the check, with its name; an allowed name that is no longer a
field is ignored. No shared file is edited, so parallel PRs cannot conflict. The decision — no
new direct fields — is unchanged.

*Amendment (2026-10-04).* The frozen baseline has been retired (#11337).
Every direct field now appears in `scripts/interp-fields.d/<subsystem>.txt`,
including fields of subsystems not yet extracted. A future extraction adds its
holder name to that subsystem's file; removed field names may remain until a
later cleanup. This replaces the single shared baseline with subsystem-owned
lists while preserving the no-new-direct-fields rule. The `handoff` list
records existing side channels pending their removal under D3.

### D5. Upward calls go through traits defined below and implemented above

A lower layer that needs a service from the runtime declares a narrow trait for it. The runtime
implements the trait. Which of two forms to use depends on whether the service needs a specific
interpreter:

- **Instance-bound** (the service reads one interpreter's state): the trait object is a
  parameter. The precedent is `value::signature::SubsetBases` (#11130): building a `Parameter`
  needs a subset's base type, so the builders take `Option<&dyn SubsetBases>`, and
  `Some(self)` call sites coerce unchanged.
- **Process-global** (the service does not depend on an instance): the lower layer holds a
  `OnceLock<&'static dyn Trait>` (or a `fn` pointer) that the runtime registers once at
  startup. The precedent is `wasm_sched::set_timer_source` (#10909). This form covers:
  - the parser's **compile-time host**: `run_slang_activation` and `probe_module_exports`,
    both instance-free (each spawns a thread with a fresh `Interpreter`);
  - the **scheduler** used by `value`'s promise path and by `gc::stw` (`submit`,
    `keeper_mark`, `defer_until_yield`, `enter_blocking`, `vm_poll::poll`).

  An unregistered host is a programming error (`expect` with a message naming the missing
  registration), not a silent no-op. Only a test that drives the parser without a runtime can
  hit it.

Traits are for cold edges: parse-time execution, promise scheduling, error construction. A
hot VM path never goes through a trait object. If a hot edge appears, the data it needs moves
down instead.

### D6. Pure catalog lookups keep moving down

The phase-1 rule still holds: a pure helper or table that a lower layer calls moves down, into
`value/` or a leaf module listed in `check-layer-deps`'s `LOWER`, and its old path stays as a
re-export. The parser's catalog lookups and `source_has_no_precompilation` are in this class.
A trait is only for an edge that really calls back into the runtime.

### D7. The crate split is not decided here

Phase 4 (an `ast` + `value` + `parser` + `env` + `gc` lower crate) is a separate decision with
these preconditions:

- `check-layer-deps` reaches 0 for those modules;
- the `opcode` placement question below is resolved;
- a measurement shows the split pays for itself. A release build is not incremental, and
  `cargo build --timings` / `-Z time-passes` should show how the lib's time divides between the
  frontend and codegen. The expected build gain is modest (roughly 20-30% at best), so the
  goal of phases 1-3 is maintainability. A faster build would be a bonus, not the justification.

## Alternatives considered

- **Extract subsystems by co-occurrence clustering.** Rejected: phase 2 tried it, and the 90
  clusters follow file layout (the accessor files) instead of meaning.
- **Move the VM out of `Interpreter` first.** Rejected: `frame` is the VM, and 402 files touch
  it. Moving the *other* subsystems out shrinks `Interpreter` to the VM without touching the
  hottest code.
- **A `HandoffState` struct for the `pending_*` fields.** Rejected: it would give an
  implicit-argument smell a name and a type, and leave the leak-on-early-return hazard in place.
- **Thread-locals or process globals per subsystem.** Rejected: they hide state, make
  `clone_for_thread`'s per-thread policy implicit, and break the "one interpreter per thread"
  model.
- **`&mut Interpreter` passed down to the parser (or a `dyn` on hot paths).** Rejected: the
  lower layer would still name the runtime, and a `dyn` on a hot path costs an indirect call per
  operation.
- **Split the crate first and sort out the cycles inside it.** Rejected: Rust permits inherent
  `impl`s only in the defining crate, so the cycles have to go before the split, not after.

## Open questions

- **`opcode` / `CompiledCode` placement.** `value::SubData` owns `Arc<CompiledCode>`, so if
  `value` is in the lower crate, `CompiledCode` must be too. But `CompiledCode` embeds compiler,
  VM and TRIR types. There are two options: (a) move those types down with it, so the lower
  crate grows to include the bytecode representation; or (b) make `SubData` hold the compiled
  body through an opaque handle that the upper crate downcasts. A downcast on every call costs
  something, so this needs measuring before phase 4.
- ~~**`current_package`'s home** (D2 step 5).~~ Settled: `frame` (see Implementation status, `types`).
- **Thread policy of each cache.** `clone_for_thread` starts all caches empty today. Whether some
  (the resolution caches of a large loaded program) should be shared should be measured on a
  spawn-heavy benchmark, not assumed.

## Implementation status

- Phase 1 (move misplaced helpers down, `check-layer-deps` ratchet): 208 → 71 upward references
  in #10809, #10837, #10871, #10909, #10973, #11120, #11130. Ongoing under D6.
  The #20250 regex-parser campaign has moved flat syntax checks and nested
  assertion scanners into lower leaves. Its named subrule atom lookup now
  also lives in `src/regex_named_lookup.rs`: the parsed spec, interpolation
  call spelling and text-keyed memo no longer name the runtime. The remaining
  parser-to-runtime edge still enters the structural `RegexParser`; moving it
  requires separating `RegexPattern`'s syntax from its runtime-derived caches.
- Phase 2 (state map): done in #11141.
- Phase 3 (this ADR): D4 ratchet landed (`make check-interp-fields`, baseline 439).
  - `guards`: done. `RakuCycleGuards` (`src/runtime/raku_cycle_guards.rs`) holds the two
    `.raku` render guards as one generic `CycleGuard<K>`; 439 → 436 fields.
  - `caches`: done. `ResolutionCaches` (`src/runtime/resolution_caches.rs`) holds the 51
    cache fields, all started fresh in a spawned thread; 436 → 386 fields. A single
    invalidation entry point is a follow-up: this step only moved the fields.
  - `regex`: done. `RegexGrammarState` (`src/runtime/regex_grammar_state.rs`) holds the 10
    regex/grammar/slang fields, all started fresh in a spawned thread; 386 → 377 fields.
  - `module` visibility (out of order, from ADR-11136's needs): `ModuleVisibility`
    (`src/runtime/module_merge.rs`) took the seven ADR-11136/#7797 tables instead of adding
    them to `Interpreter`.
  - `async`: done. `AsyncState` (`src/runtime/async_state.rs`) holds the 23
    gather/lazy-pull/supply/react fields, all started fresh in a spawned thread; 375 → 353.
  - `eval`: done (2026-12-12, after the bounded steps below). The rules were split first:
    `pending_eval_context_routine`, an implicit argument of the EVAL compile, is now
    classified `handoff` and stays a direct field for D3. `EvalState`
    (`src/runtime/eval_state.rs`) holds the other five: the three `MAIN` fields, which a
    spawned thread copies, and `repl_compiler`/`last_value`, which it starts fresh; 73 → 69.
  - `threads`: done. `ThreadSharing` (`src/runtime/thread_sharing.rs`) holds the 13
    shared-store/masking/lock fields. Its policy is the first non-uniform one, and it is now
    one method: `fork_for_thread(captured_scalars)` makes the store a child lineage, seeds the
    redeclared set from the block's captured scalars and the parent's parameter shadows,
    shares the two dirty sets and starts the rest fresh; `root()` is the main interpreter's.
    353 → 341 fields.
  - `topic`: done. `TopicState` (`src/runtime/topic_state.rs`) holds the 22 `$_`-source,
    given/when, smartmatch-context and per-loop scope fields, all started fresh in a spawned
    thread; 340 → 319 fields.
  - `control`: done. `ControlState` (`src/runtime/control_state.rs`) holds the 25
    CONTROL/CATCH, `let`/`temp`, phaser, `once` and exit-status fields. `new()` starts `once`
    ids at 1; `fork_for_thread` shares the `once` store and continues its ids, the rest fresh.
    `pending_dispatch_error` stayed (a D3 side channel, now classified `handoff`); 319 → 295.
  - `dispatch`: done. `DispatchState` (`src/runtime/dispatch_state.rs`) holds the 30
    dispatch-stack, `.wrap`, operator-table, function-key-index and dispatch-flag fields;
    `fork_for_thread` carries the operator tables, `.wrap` chains and stub decl sites over and
    starts the rest fresh; 295 → 266.
  - `lexicals`: done. `LexicalState` (`src/runtime/lexical_state.rs`) holds the 41 `our`/
    package/unit-lexical, `state`, escaping-`our`, lexsub-alias, nested-capture, readonly and
    block-declaration fields. `new()`/`fork_for_thread()` are exactly the entries
    `Interpreter::new`/`clone_for_thread` spelled out per field, comments included; 266 → 226.
  - `io`: done. `IoState` (`src/runtime/io_state.rs`) holds the 14 output-sink, `warn`
    suppression, IO-handle, program-path/chroot, newline-mode, encoding-registry and TAP
    fields; `fork_for_thread` also takes over the per-thread output-sink and handle-snapshot
    construction `clone_for_thread` did inline. The four declarator-doc fields
    (`doc_comments`, `doc_comment_list`, `why_cache`, `why_object_cache`) were re-classified
    from `io` to `module` -- they are per-compilation-unit metadata, saved and restored
    around a module load -- and moved into their own `DeclaratorDocs` holder
    (`src/runtime/declarator_docs.rs`), so that save/restore is one clone; 226 → 210.
  - `module`: done. `ModuleState` (`src/runtime/module_state.rs`) holds the 69 search-path,
    loaded-module, per-load compunit/package, export/import, operator-import, distribution
    and lexical-pragma fields (`DeclaratorDocs` stays a sibling holder of the same
    subsystem). `new()`/`fork_for_thread()` are exactly the entries `Interpreter::new`/
    `clone_for_thread` spelled out per field, comments included; 210 → 142.
  - `types`: done. `TypeState` (`src/runtime/type_state.rs`) holds the 41 registry,
    type-metadata and class/role/enum/subset declaration fields; `fork_for_thread` keeps the
    copy-on-write registry/instance-metadata snapshots and the declared-name tables and starts
    the in-flight declaration state fresh; 142 → 102. The open question of D2 step 5 is settled:
    `current_package_sym` is `frame`. The VM switches it on every method dispatch and restores it
    on return, as it does the routine stack, so it describes the running code and not the type
    registry. It stays a direct field.
  - Next: phase 3 has extracted every bounded subsystem. What is left on `Interpreter` is the
    `frame` core (D1) and the `handoff`/`eval` side channels, which D3 turns into explicit
    parameters.
- D3, first batch (2026-10-04): 102 → 94 fields. Each side channel took the form its data
  flow already had, and three of them were leaking:
  - `subset_where_fail` is returned through `type_matches_value_why`'s out-parameter. As a
    field, a smartmatch's rejection was reported by a later, unrelated type check.
  - `in_does_rhs` is a compile-time shape, as in Rakudo: a top-level single-argument call on
    the right of `does`/`but` is a role initializer (`JumpIfNotRole` + `MakeRoleInit`). As a
    flag, an operand that died left every later `R(v)` answering a Pair.
  - `recorded_free_var_writes` reaches EVAL through the carrier's existing
    `free_var_writes_out` parameter.
  - `pending_call_topic_bare`/`pending_call_topic_source` are a `TopicArgSite` parameter of
    `vm_call_on_value_at` → `call_compiled_closure_at` → the closure entry.
  - `shaped_decl_context` is bit `SHAPED_DECL` of the mark-context family it always behaved
    like (set by a `Mark*` op, consumed by the next store, isolated across calls).
  - `type_meta_key_cache` and `container_element_proxy` were misfiled: they are memos, now in
    `ResolutionCaches`.
  - Not every pair has a call path: `sigilless_bind_source` crosses a statement boundary
    between its two opcodes, so it needs the compiler to fuse them first.
- D3, `pending_dispatch_error` (2026-10-04): 94 → 93 fields. One field carried two
  unrelated channels, and both now return their error:
  - Routine resolution returns `Resolved` (`Result<Option<Arc<FunctionDef>>, RuntimeError>`)
    from `settle_ranked_matches` up through `resolve_function_with_types`,
    `resolve_proto_candidate_with_types`, `resolve_function_with_alias` and the
    multi-resolution cache. A caller that dispatches the call it resolved propagates the
    error; a probe drops it. Before, every caller had to know whether to take, clear, or
    save and restore the field around its own resolve.
  - Smartmatch threads an error sink (`smart_match_into` / `vm_smart_match_into`) through
    its recursion, and `try_smart_match` returns it to `~~`, `when`, `grep` and `first`.
    As a field, only `~~` took it: a `grep` whose `ACCEPTS` died swallowed the exception, and
    the next unrelated `~~` raised it.
- D3, `element_share_pending` (2026-10-04): 93 → 92 fields. `MarkElementShare` was always
  emitted immediately before the one `IndexAssignExprNamed` that consumed it, so the fact is
  now that op's `element_share` operand, fixed at compile time. A mark whose consumer is the
  next op takes this form; one whose consumer is some later store stays in the mark-context
  word (`SHAPED_DECL`). `rw_param_rebinds` is refiled as `frame`: it is saved and restored
  with each VM call frame.
- D3, dead carrier channels (2026-11-17): 90 → 85 fields. Five side channels had lost one end
  and had nothing left to convert: `pending_supply_block_body`, `pending_supply_emitter_sym`,
  `pending_supply_authoritative_free_vars` and `pending_eval_rw_tail` had no writer (the
  carrier only took, restored and cleared them), and `last_block_my_declared` had no reader.
  They went with the carrier's `CarrierPostCompile` mutation and its compile-cache key fields.
- D3, `vardecl_init_raw` (2026-11-17): 85 → 84 fields. Its consumer is a later op, not the
  store, so it became two things: the raw initializer stays on the stack for the one
  `ApplyVarTrait { raw_init: true }` the compiler names (`StashVarDeclInit { keep_raw }`
  duplicates it below the store's operand), and the store's "a trait takes the raw value"
  question is the mark-context bit `TRAIT_INIT`. A compiler-named consumer cannot leave a
  stale value for an unrelated declaration, which the field could.
- D3, `pending_where_exception` (2026-11-17): 84 → 83 fields. The matchers return a dying
  `where` clause's exception (`Result<bool, RuntimeError>`) and method resolution returns
  `MethodResolved`, the method twin of `Resolved`; the dispatch funnels raise it, probes drop
  it. The backstop `exec_one` ran after every op is gone with the field.
- D3, `pending_sigilless_store` (2026-11-17): one field fewer. `CheckReadOnly` moved after the
  RHS, immediately before the store it guards (rakudo's evaluation order), so its "assign
  through the bound value" verdict is the mark-context bit `SIGILLESS_STORE` that store
  consumes. The name the field carried only told stores apart; adjacency does that now.
- D3, `sigilless_bind_source` (2026-11-17): one field fewer. The pair crosses the store, so
  the verdict rides the stack under the bind source to the `MarkSigillessBind { from_stack }`
  the compiler pairs with it (the PR-2 `vardecl_init_raw` form), and the store lane's question
  is the mark-context bit `BOUND_VALUE`. The "statement boundary" noted in the first batch is
  only the compiler's: both ops are emitted within the declaration's own `compile_stmt`.
- D3, `inline_control_env_writes` (2026-11-17): one field fewer. Only its length was ever read,
  and it never shrank; it is `ControlState::inline_env_write_gen`, a counter of resumed
  CONTROL handlers' env writes that a closure call compares with its value at entry.
- D3 end (2026-12-16): ADR-21711 converted or refiled the last 23 `handoff` fields (`CallSite`
  facts, the `ACCESSOR_REF` mark bit, `SlotCoherence`, refilings to `frame`/`lexicals`/
  `TypeState`/`EvalState`), and `handoff.txt` was deleted (#22393).
- State on 2026-12-17 (main 63bf0064): `check-layer-deps` has **0** upward references
  (#20250 moved the regex pattern parser below the parser; the D5 compile-time host and
  `scheduler_host` carry the essential upward calls). `Interpreter` has **53** direct fields:
  38 `frame` fields (D1's execution core) and one holder per other subsystem (`lexicals` also
  keeps the `array_share_active` gate, `module` the `DeclaratorDocs` sibling). The D1 field
  shape is reached. The 200 names of removed fields were dropped from
  `scripts/interp-fields.d`, so a removed field cannot come back unnoticed.
- What D1 has not reached yet is the method half: "receives the `Interpreter` methods that touch
  only its own state, as its own methods". A scan of the 1,425 files with an
  `impl Interpreter` block (9,506 `fn`s) found 399 methods whose only `self` state is one
  holder and that call no other `self` method (module 99, types 62, lexicals 48, dispatch 41,
  control 28, async 25, caches 22, io 20, threads 12, regex 12, eval 10, others 20), 739 more
  that touch one holder but also call other `Interpreter` methods, and 2,396 that touch no
  `self` state at all. The crate split (D7) needs this half, because an inherent `impl` cannot
  leave the crate that defines its type.
- Method half, second pass (2026-12-18): following the calls closes the gap. A method moves when
  its only state is one holder and every `self.m()` it makes moves to the same holder (a fixpoint
  over the 9,492 `impl Interpreter` functions); 508 moved (`TypeState` 359, `LexicalState` 40,
  `IoState` 33, `DispatchState` 28, `ModuleState` 22, eight more holders 28). What stays reads a
  frame field (about 2,300), spans holders (about 350), passes `self` on, or touches no state
  (about 6,400 functions, mostly the VM's own orchestration): by D1 these stay on `Interpreter`.
- Associated functions (2026-12-18): 1,664 functions in `impl Interpreter` blocks took no `self`
  at all, so the type was only a namespace for them. They are now free functions in the module
  that already held them (`runtime` 1,078, `vm` 577, `trir` 9). About 430 stay: they name `Self`
  as a type, are part of the public API, share a name with another function, or are reached
  through a private module. With this the D1 method half is done; what remains on `Interpreter`
  needs the frame or more than one holder, which D1 keeps there.
