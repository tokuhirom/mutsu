# ADR-21711: End state of the remaining `handoff` fields

- **Status**: Accepted (2026-12-13, by the maintainer); Amendment 1 Accepted (2026-12-16, by the maintainer); Amendment 2 Accepted (2026-12-16, by the maintainer)
- **Issue**: [#21711](https://github.com/tokuhirom/mutsu/issues/21711)
- **Amends**: [ADR-10779](10779-interpreter-subsystems-and-upward-call-traits.md) D3 for the 23
  fields listed below. D1, D2, D4-D7 and the rest of D3 are unchanged.

## Context

ADR-10779 D3 says each `handoff` field of `Interpreter` "becomes a function parameter or a
return value along the call path that carries it", and rejects a `HandoffState` struct. Since
2026-10-04 that rule removed 16 fields, each in the form its data flow already had: a parameter
(`TopicArgSite`), a return value (`Resolved`, `MethodResolved`), a compile-time operand
(`element_share`), a mark-context bit (`SHAPED_DECL`, `TRAIT_INIT`, ...), a value carried on the
stack to a compiler-named consumer, or a refiling (`rw_param_rebinds` to `frame`,
`type_meta_key_cache` to the caches).

`scripts/interp-fields.d/handoff.txt` still names 23 live fields (68 direct fields in total,
2026-12-13). The last two status notes on #10779 found that none of them converts mechanically.
A survey of each field's writers and readers explains why: they are different kinds of state,
and only the first group has the shape D3 assumes.

### Group 1: call-site facts read by dispatch and the binder (7 fields)

Set by a call opcode (or a `Mark*` op just before it) and read only by the dispatch of that call
and the callee's binder, before the callee's body runs. Each one already guards by hand against
leaking into a nested call, which is the hazard D3 names: take-at-entry (`static_call_args`,
`pending_skip_constraint_recheck`, `pending_raw_invocant`, `accessor_ref_pending`) or
publish-and-restore around the call (`literal_native_args`, `pending_call_arg_sources`).

| field | writer | reader |
|---|---|---|
| `pending_call_arg_sources` (`Arc<Vec<Option<String>>>`) | `decode_arg_sources` at the call op; `nextsame`/wrap re-dispatch | binder (rw writeback names), `dd`, `map`/`grep`, `classify`, `=:=` |
| `pending_call_arg_source_slots` | `decode_arg_sources` | binder, which copies it into `pending_rw_writeback_slots` |
| `literal_native_args` (`u32` mask) | `exec_call_func_op`, TRIR `exec_call`, nqp calls | `unwrap_varref_for_dispatch` (multi dispatch) |
| `static_call_args` | `exec_call_func_op`, TRIR `exec_call` | binder's `enhance_binding_error` |
| `pending_skip_constraint_recheck` | `dispatch_func_call_inner`, `compiled_mut_resolved_dispatch` | `bind_function_args_values_inner` |
| `pending_raw_invocant` | `arm_raw_invocant_arrival` (method-call op) | the two compiled-method binders |
| `accessor_ref_pending` | `MarkAccessorRefContext`, `MarkLvalueInvocantRefContext`, `MarkRwArgRefContext{,Callee}` | the next `CallMethod(Mut)` (about 15 readers, including the JIT site arm, `vm_jit_site_arm.rs`, and the method-site IC guard, `vm_method_site_ic.rs`) |

### Group 2: the dual-store reconciliation log (7 fields)

`locals` (slots) and `env` (names) are both stores today. These fields record by-name `env`
writes that have not yet reached the slot of the frame that owns the variable, and the call
sites that drain them into slots. docs/vm-single-store.md describes the mechanism (class R2,
"logged-name writeback at the return boundary", and Slice F).

| field | lifetime |
|---|---|
| `carrier_writes` | one EVAL / interpreter-fallback carrier; names written while it runs |
| `pending_local_updates` | one regex match; variables a code block assigned |
| `pending_rw_writeback_sources` | from a callee's return to the caller's call op |
| `pending_rw_writeback_slots` | from argument binding to the drain, tagged with the owning frame depth |
| `pending_caller_var_writeback` | **retained across frames** until a frame that owns the slot absorbs it (`$CALLER::x = v`); no owning depth is known when it is written |
| `pending_runtime_name_writes` | subset of the above whose name was resolved at run time; carried across frame boundaries |
| `pending_alias_bind_names` | from a closure's `:=` to the caller resolving them into `local_bind_pairs` |

These are not arguments of one call. Several deliberately outlive the call that produced them,
and the producer is often arbitrary user code (a regex code block, an EVAL'd snippet, a Proxy
`STORE`). As parameters they would have to be threaded through every call path and returned
through every return path, for state whose end state is to disappear: once a by-name writer
knows its slot (vm-single-store R1) its entry in this log is no longer needed.

### Group 3: extent state, frame state and a gate (9 fields)

These are read by code that runs *inside* the region or frame they describe, often in the
callee's body, so no parameter of one call reaches the readers.

- `rw_return_context`: set (`|=`) around the indirect block call of an `is rw` routine, and read
  by ops executing in that block's body (`vm_var_assign_local_get.rs`, `vm_get_global.rs`,
  `vm_index_upvalue.rs`, `vm_jit_element_step.rs`, `vm_kernel_elem.rs`) so scalar reads keep
  their container. `vm_call_named` resets it to `false`.
- `in_lvalue_assignment`: set and restored around `f() = v` / `$o.m = v` lvalue paths, and read
  by the call path (no auto-`FETCH` of a `Proxy` return). Nested calls made in that region see it
  too.
- `test_pending_callsite_line`: set by every call dispatch, injected into `cur_source_line` at
  function entry, read by `Test` assertions, the deprecation warning (`class_dispatch.rs`) and
  `die`'s line (`builtins_control_flow.rs`), and cleared by every nqp op (inline in the JIT's
  Tier B, at a fixed offset from `vm_jit_layout`) and the `GetBareWord` family. It is read in the
  callee's extent, so it is frame state, not a call argument.
- `local_bind_pairs`: an intra-frame alias table between two of the running frame's own slots
  (`slot_is_bind_pair_source`), saved and restored with every call frame. It is frame state like
  `rw_param_rebinds`, not part of the reconciliation log.
- `trait_mod_writeback_key`, `trait_mod_writeback_value`, `trait_mod_attr_writeback_value`: the
  key is armed around a user `trait_mod:<is>` handler. While it runs, any `does`/`but` on the
  armed target records its result in the two value fields, and `apply_attribute_traits` reads
  them afterwards (#8806). The handler is user code, so no call path connects the `does` to the
  reader.
- `pending_eval_context_routine`: computed by `EVAL ..., context => $ctx` and read while that
  EVAL unit compiles. A nested context-less EVAL inside the snippet inherits it, so it is the
  extent of the outer EVAL, not an argument of one compile (#21144 note).
- `array_share_active`: set once when the first `=`-array-shared scalar appears, never reset.
  It is a gate for a fast path, not a handoff.

## Decision

### E1. Call-site facts become one `CallSite` parameter

The call opcode builds a `CallSite` value and passes it by reference down the dispatch path to
the binder (and to the built-in dispatcher for the built-ins that read argument names). It
replaces six fields:

```rust
pub(crate) struct CallSite<'a> {
    pub arg_sources: Option<&'a Arc<Vec<Option<String>>>>,
    pub arg_source_slots: &'a FxHashMap<Symbol, u32>, // or a slice decoded from the op
    pub literal_native_args: u32,
    pub static_args: StaticCallSite,
    pub skip_constraint_recheck: bool,
    pub raw_invocant: Option<&'a PendingRawInvocant>,
}
```

This is a parameter, not the `HandoffState` that ADR-10779 rejected. That alternative was
rejected because a struct field keeps the leak-on-early-return hazard. A `CallSite` lives in
the caller's native stack frame for one call. A nested call builds its own, so none of the
take-at-entry and save/restore code above is needed, and a forgotten take can no longer leak a
fact into an unrelated call. Grouping the facts matters for cost: one pointer argument
replaces up to six store/restore pairs on the call path.

A re-dispatch that has no call opcode of its own (a proto's `{*}`, `nextsame` and kin)
builds its own `CallSite` from the copy it already saved (`ctx.call_arg_sources` in
`dispatch_proto_call.rs`), instead of re-publishing a field.

Only facts whose every reader runs before the callee's body qualify. A fact read by the
callee's body (group 3) cannot be a `CallSite` member, because the body's ops do not receive
the parameter.

Field names are indicative. Each implementation slice may shape the struct to what its call
path needs (for example, the arg-source slots may become a slice decoded from the opcode).

### E2. `accessor_ref_pending` becomes a mark-context bit, taken before any guard

Its writers are `Mark*` ops and its consumer is the next `CallMethod(Mut)`, which is the
"one-shot flag consumed by the next op" shape of the mark-context word. Three of its four
writers decide at run time whether to set it, so it is the bit `ACCESSOR_REF` (the
`SHAPED_DECL` form) rather than a compile-time operand.

`MarkContextGuard` saves, clears and restores the whole word on 14 call paths. A bit that is
still set when a guard is installed would be invisible to its consumer, and would reappear
after the guard restores the word. So the rule is: **the `CallMethod(Mut)` op takes (reads and
clears) `ACCESSOR_REF` into a local at its entry, before any path that installs a
`MarkContextGuard`**, and passes the local down; no later reader reads the bit from the word.
That is the take-at-entry the field already has at its two main readers, made the only form.

The slice converts all about 15 readers, including the JIT site arm and the method-site IC
guard, and reports a `bench-det` A/B (perf-tuning skill), because those readers are on the
method-call fast path. Folding the run-time test into the consumer and making it an operand is
a later option, not part of this decision.

### E3. The reconciliation log moves into one embedded `frame` holder, unchanged

The 7 group 2 fields move into one holder, `SlotCoherence`, filed under `frame` (ADR-10779 D1:
`frame` is the execution core). The holder is a plain struct embedded in `Interpreter`, not a
`Box`, so a field access stays one offset from `self`. They are not converted to parameters.
Each field leaves when the single-store work makes it unnecessary, and the holder goes when it
is empty.

The move is behavior-preserving: fields and their methods move, nothing else. Several of these
fields are saved and restored on every call, so the PR still reports a `bench-det` A/B.

Discarding a frame's entries when an exception unwinds it is a separate question, decided per
field in its own slice, because the fields do not share one meaning of "owner":
`pending_rw_writeback_slots` already records its owning depth, `pending_rw_writeback_sources`
belongs to the caller of the call that returned, and `pending_caller_var_writeback` (with
`pending_runtime_name_writes`) has no owning depth at all: it is retained until some frame that
owns the slot absorbs it.

This is a different thing from the rejected `HandoffState`. That struct would have named a
set of implicit arguments. `SlotCoherence` names state whose lifetime spans frames and whose
removal is planned by a different design (docs/vm-single-store.md).

### E4. Extent and frame state move to their subsystems

- The three `trait_mod_*` fields become one member of the existing `TypeState` holder
  (`self.types`), `trait_capture: Option<TraitWritebackCapture { key, last_value, attr_value }>`.
  Arming it is a guard that saves and restores the previous capture, which is what the nested
  save/restore sites do today by hand. No direct field is added.
- `pending_eval_context_routine` moves into `EvalState` (the `eval` holder from #21144). It
  keeps its save/restore around each EVAL call, and that save/restore is what gives a nested
  EVAL the inheritance it needs.
- `rw_return_context`, `in_lvalue_assignment` and `test_pending_callsite_line` are refiled as
  `frame`. They stay direct fields: hot VM ops and the JIT read them, and the JIT addresses
  `test_pending_callsite_line` by offset.
- `local_bind_pairs` is refiled as `frame`, as `rw_param_rebinds` was.
- `array_share_active` is refiled as `lexicals` (a gate on the `=`-array-share markers). It
  stays a direct field, because the `SetLocal` fast path reads it.

### E5. Order and accounting

1. Refilings with no code change: `rw_return_context`, `in_lvalue_assignment`,
   `test_pending_callsite_line`, `local_bind_pairs` to `frame`; `array_share_active` to
   `lexicals`.
2. E4: `trait_capture` in `TypeState`, then `pending_eval_context_routine` into `EvalState`.
3. E2 (`ACCESSOR_REF` bit), with its `bench-det` A/B.
4. E3: `SlotCoherence`, one PR (fields move, methods keep their names), with its `bench-det`
   A/B. Per-field unwind rules follow as separate slices, if any field needs one.
5. E1, in slices from the narrowest call path to the widest: `static_call_args` +
   `literal_native_args` + `skip_constraint_recheck`; `raw_invocant`; `arg_sources` +
   `arg_source_slots`.

Each slice on the call path (E1, E2, E3) reports a `bench-det` A/B in its PR. A slice that slows
a call-dominated row by more than 1% is not merged as it is.

Expected result: 68 to 51 direct fields, and `handoff.txt` empty. After that, D4's `handoff`
category has no members, and the ratchet file can be deleted. Moving the three refiled flags
off `Interpreter` (for example onto the call frame) is possible later, but is not decided here.

When this ADR is Accepted, ADR-10779's Status line gets the suffix "D3 partly superseded by
ADR-21711" in the same PR that changes this ADR's Status.

## Consequences

- D3 is complete when these slices land: no field is classified `handoff` any more. Some
  `pending_*` names remain, refiled as frame state (`test_pending_callsite_line`) or inside
  `SlotCoherence`, until the single-store work removes them.
- The binder's signature grows by one `&CallSite` argument. Call paths that build no call-site
  facts (internal calls from built-ins) pass `&CallSite::NONE`.
- Group 2 stays as state until the single-store work removes it. The field count does not reach
  its floor through this ADR alone.
- The leak class D3 named goes for group 1 by construction (a stack value cannot outlive its
  call). Group 2 keeps its current behavior until a per-field slice decides otherwise.

## Alternatives considered

- **Convert all 23 to parameters (D3 as written).** Rejected: group 2 entries are produced by
  user code and outlive the producing call, and group 3 is read inside the callee's body or
  across user code. Threading them would add a parameter to every call and return path for
  state that is not an argument, and retain-on-miss (`pending_caller_var_writeback`) cannot be
  expressed as a return value at all.
- **One parameter per call-site fact.** Rejected: six new arguments on the hottest path, and
  every intermediate dispatch function would forward each one.
- **Put the call-site facts on `VmCallFrame`.** Rejected: a frame is pushed after dispatch has
  already resolved the candidate, but multi dispatch reads `literal_native_args` and the
  constraint-recheck flag before then. Several light call paths push no frame at all
  (ADR-7565).
- **Put `rw_return_context` and `in_lvalue_assignment` in `CallSite`.** Rejected: their readers
  run in the callee's body and in nested calls, which do not receive the parameter.
- **Leave group 2 in `handoff.txt`.** Rejected: it keeps a category whose rule (become a
  parameter) the fields cannot follow, so the ratchet would describe a plan nobody can carry
  out.

## Open questions

- `rw_return_context` is OR-ed into the current value (`|=`), so a nested call inherits it, but
  `vm_call_named` resets it to `false`. `in_lvalue_assignment` is likewise visible to nested
  calls made in its region. Whether that inheritance is intended or an accident decides whether
  they can later become flags of the frame they describe; E4 only refiles them.
- Built-ins that read argument names (`dd`, `map`, `grep`, `classify`, `=:=`) need the
  `CallSite` from the built-in dispatcher. If that dispatcher's signature turns out to be too
  wide to change in one slice, a narrower interim form is to pass only `arg_sources` to it.

## Amendment 1 (Accepted, 2026-12-16): `pending_raw_invocant` is dispatch extent state

E1 lists `raw_invocant` as a `CallSite` member and states its own precondition: "Only facts
whose every reader runs before the callee's body qualify." Working the E1 slice for it found
that `pending_raw_invocant` does not meet that precondition, so E1 cannot carry it.

**Why it is not a call-site fact.** The channel (`src/vm/vm_raw_invocant_arrival.rs`) is armed
by `CallMethodMut` and consumed by the binder of the method that finally binds the invocant.
On three arming paths user code runs between the two, and a fourth reaches the binder through
the generic method-call entry:

- a non-transparent `proto method` (`vm_call_method_mut_ops.rs`, `try_proto_method_body`): the
  proto's own body runs, and its `{*}` binds the candidate;
- a dispatcher wrap chain (`run_dispatcher_wrap_chain`), which runs the wrappers first;
- a user `method ^find_method` (`arm_raw_invocant_for_found_method`): the found method is
  invoked through the general call;
- a `but`-mixed role method (`raw_invocant.rs`), armed around a `call_method_with_values`
  re-entry.

A parameter cannot cross the proto body's bytecode to its `{*}` op. The other route E1 names for
a re-dispatch, a saved copy in the dispatch context as `call_arg_sources` has, would still have
to reach the binder through `call_method_with_values` (520 call sites) and the mixin, straight
lane and compiled-direct entries, which read the channel only as a gate
(`pending_raw_invocant.is_none()`) on their fast paths. That threads an argument through the
whole generic method-call surface for a fact that is armed on few calls.

What already makes the channel safe across that user code is its consumer, not its lifetime:
`take_raw_invocant_arrival` binds only for a matching method name and a parameter that really is
a raw invocant (`param_is_raw_invocant`), and the arming site disarms it when the dispatch
returns. A nested dispatch made in between cannot mis-bind it.

**Decision.** `pending_raw_invocant` is refiled as extent state of the `dispatch` subsystem, in
the form E4 gives the other fields that span user code: it moves unchanged into `DispatchState`
(`self.dispatch.raw_invocant_arrival`), with its arm/disarm pairs and its two `take_*`
consumers. It leaves `handoff.txt`. No call path changes, so the slice is behavior-preserving
and needs no `bench-det` A/B beyond confirming the move adds no instructions on the
`CallMethodMut` gate (one field load at a new offset).

**Effect on E5.** Step 5 becomes: `static_call_args` + `literal_native_args` +
`skip_constraint_recheck` (done: #21939, #22055, #22361); `arg_sources` + `arg_source_slots`.
`raw_invocant` moves to step 2 (E4).

**Alternative rejected.** Keep `raw_invocant` in E1 and add a `CallSite` argument to
`call_method_with_values` and its 520 callers, plus a saved copy in the proto and wrap dispatch
contexts. It removes no hazard the name and parameter checks do not already remove, and it
costs every method call a wider signature.

## Amendment 2 (Accepted, 2026-12-16): the argument sources stay a channel past the named-sub path

E1's last step moves `arg_sources` and `arg_source_slots` into `CallSite`. The first slice did
that for the named-sub path (#22375): the five `CallFunc` paths that reach
`call_compiled_function_named` hand the names to the bind in `CallSite::arg_sources`, and the
binder reads them as `ArgSourcesFrom::Site`. Surveying the rest found the same obstacle as
Amendment 1, on a larger scale.

**Where the rest of the readers are.** `pending_call_arg_sources` has about 125 writers in 43
files and about 47 non-consuming readers (`pending_call_arg_sources()`, `..._handle()`,
`arg_source_is_scalar_var`, `container_of_arg_source`) besides the binder. The remaining
writers publish the names for a callee reached through:

- `call_method_with_values` (520 call sites) and the method lanes (`vm_*_lane.rs`,
  `vm_method_straight.rs`, `vm_user_new_*.rs`), for every method call;
- `call_sub_value` (238 call sites) and `vm_call_on_value_at`, for a value call, whose branches
  include a wrap chain and a captured dispatcher that run user code before the bind;
- `call_function_compiled_first` and the built-in dispatcher, for the built-ins that read the
  names (`dd`, `map`, `grep`, `classify`, `=:=`, `tail`) or hold them while they call user
  blocks (`reduce`: #8614 is the binder's length check against exactly that);
- the re-dispatches (`nextsame`, a proto's `{*}`), which re-publish a saved copy.

The same table is also read *across* user code on purpose: `without_pending_call_arg_sources`
exists because a Seq receiver's reification runs a user method between the publish and the
consumer (#17935). That is extent state, the case Amendment 1 settled for `raw_invocant`.

**Decision.**

1. The named-sub path keeps `CallSite::arg_sources` (#22375). A future slice may convert another
   path whose callee is bound directly by the op (no user code in between, no generic entry),
   when it is measured to pay for itself. There is no plan to convert all of them.
2. `pending_call_arg_sources` and `pending_call_arg_source_slots` are refiled, unchanged, as
   extent state of the `dispatch` subsystem (`DispatchState::call_arg_sources`,
   `DispatchState::call_arg_source_slots`), with their accessor methods. They leave
   `handoff.txt`. The binder's take-at-entry and the length check stay as they are.
3. E5 step 5 ends with this refiling. With Amendment 1 and this one, `handoff.txt` holds none
   of the 23 fields this ADR covers.

**Alternative rejected.** Continue E1 as written: a `CallSite` (or an `arg_sources` argument)
through `call_method_with_values`, `call_sub_value`, the built-in dispatcher and the method
lanes, plus a saved copy across every wrapper and Seq reification. That is the "thread it
through every call path" cost the ADR rejected for groups 2 and 3, for about 800 call sites. And
a reader that runs after user code would still need the channel.


## Outcome (2026-12-16)

E5's last step landed in #22391. No `Interpreter` field is classified `handoff` any more. The
ten names that `scripts/interp-fields.d/handoff.txt` still listed had all stopped being fields,
moved earlier by other slices. The file and the `handoff` rule in
`scripts/interp-field-matrix.py` are removed, as the Decision's accounting foresaw. A new field
that would have matched that rule is now unclassified, and `make check-interp-fields` makes its
author place it deliberately.
