# ADR-21711: End state of the remaining `handoff` fields

- **Status**: Proposed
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
A survey of each field's writers and readers explains why: they are three different kinds of
state, and only the first has the shape D3 assumes.

### Group 1: call-site facts (10 fields)

Set by a call opcode (or a `Mark*` op just before it) and read by the callee's dispatch, binder
or, for argument names, a few built-ins. Each one already guards by hand against leaking into a
nested call, which is the hazard D3 names: take-at-entry (`static_call_args`,
`pending_skip_constraint_recheck`, `pending_raw_invocant`, `accessor_ref_pending`) or
publish-and-restore around the call (`literal_native_args`, `rw_return_context`,
`in_lvalue_assignment`, `pending_call_arg_sources`).

| field | writer | reader |
|---|---|---|
| `pending_call_arg_sources` (`Arc<Vec<Option<String>>>`) | `decode_arg_sources` at the call op; `nextsame`/wrap re-dispatch | binder (rw writeback names), `dd`, `map`/`grep`, `classify`, `=:=` |
| `pending_call_arg_source_slots` | `decode_arg_sources` | binder, which copies it into `pending_rw_writeback_slots` |
| `literal_native_args` (`u32` mask) | `exec_call_func_op`, TRIR `exec_call`, nqp calls | `unwrap_varref_for_dispatch` (multi dispatch) |
| `static_call_args` | `exec_call_func_op`, TRIR `exec_call` | binder's `enhance_binding_error` |
| `pending_skip_constraint_recheck` | `dispatch_func_call_inner`, `compiled_mut_resolved_dispatch` | `bind_function_args_values_inner` |
| `pending_raw_invocant` | `arm_raw_invocant_arrival` (method-call op) | the two compiled-method binders |
| `test_pending_callsite_line` | every call dispatch | `Test` assertions; cleared by every nqp op (inline in the JIT) |
| `in_lvalue_assignment` | `f() = v`, `$o.m = v` lvalue paths (save/restore) | the call path: do not auto-`FETCH` a `Proxy` return |
| `rw_return_context` | the indirect block call of an `is rw` routine (`\|=`, save/restore) | scalar reads in that block's body keep their container |
| `accessor_ref_pending` | `MarkAccessorRefContext`, `MarkLvalueInvocantRefContext`, `MarkRwArgRefContext{,Callee}` | the next `CallMethod(Mut)`, which takes it |

### Group 2: the dual-store reconciliation log (8 fields)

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
| `pending_caller_var_writeback` | **retained across frames** until the owning frame absorbs it (`$CALLER::x = v`) |
| `pending_runtime_name_writes` | subset of the above whose name was resolved at run time; carried across frame boundaries |
| `pending_alias_bind_names` | from a closure's `:=` to the caller resolving them into `local_bind_pairs` |
| `local_bind_pairs` | per call frame (saved and restored by every call path) |

These are not arguments of one call. Several deliberately outlive the call that produced them,
and the producer is often arbitrary user code (a regex code block, an EVAL'd snippet, a Proxy
`STORE`). As parameters they would have to be threaded through every call path and returned
through every return path, for state whose end state is to disappear: once a by-name writer
knows its slot (vm-single-store R1) its entry in this log is no longer needed.

### Group 3: extent state and a gate (5 fields)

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
replaces nine fields:

```rust
pub(crate) struct CallSite<'a> {
    pub arg_sources: Option<&'a Arc<Vec<Option<String>>>>,
    pub arg_source_slots: &'a FxHashMap<Symbol, u32>, // or a slice decoded from the op
    pub literal_native_args: u32,
    pub static_args: StaticCallSite,
    pub skip_constraint_recheck: bool,
    pub raw_invocant: Option<&'a PendingRawInvocant>,
    pub callsite_line: Option<i64>,
    pub lvalue: bool,      // was in_lvalue_assignment
    pub rw_return: bool,   // was rw_return_context
}
```

This is a parameter, not the `HandoffState` that ADR-10779 rejected. That alternative was
rejected because a struct field keeps the leak-on-early-return hazard. A `CallSite` lives in
the caller's native stack frame for one call. A nested call builds its own, so none of the
take-at-entry and save/restore code above is needed, and a forgotten take can no longer leak a
fact into an unrelated call. Grouping the facts matters for cost: one pointer argument
replaces up to nine store/restore pairs on the call path.

Field names are indicative. Each implementation slice may shape the struct to what its call
path needs (for example, the arg-source slots may become a slice decoded from the opcode).

### E2. `accessor_ref_pending` becomes a mark-context bit

Its writers are `Mark*` ops and its consumer is the next `CallMethod(Mut)`, which is the
"one-shot flag consumed by the next op" shape of the mark-context word. Three of its four
writers decide at run time whether to set it, so it is the bit `ACCESSOR_REF` (the
`SHAPED_DECL` form) rather than a compile-time operand. Folding the run-time test into the
consumer and making it an operand is a later option, not part of this decision.

### E3. The reconciliation log is refiled as one `frame` holder, not converted

The 8 group 2 fields move into one holder, `SlotCoherence`, filed under `frame` (ADR-10779 D1:
`frame` is the execution core). They are not converted to parameters. Each field leaves when
the single-store work makes it unnecessary, and the holder goes when it is empty. The move is
behavior-preserving. The one rule it adds is that entries carry the frame depth that owns
them, as `pending_rw_writeback_slots` already does, so a frame unwound by an exception
discards its own entries instead of leaving them for the next drain.

This is a different thing from the rejected `HandoffState`. That struct would have named a
set of implicit arguments. `SlotCoherence` names state whose lifetime spans frames and whose
removal is planned by a different design (docs/vm-single-store.md).

### E4. Extent state moves to its subsystem

- The three `trait_mod_*` fields become one `types` field, `trait_capture:
  Option<TraitWritebackCapture { key, last_value, attr_value }>`. Arming it is a guard that
  saves and restores the previous capture, which is what the nested save/restore sites do
  today by hand.
- `pending_eval_context_routine` moves into `EvalState` (the `eval` holder from #21144). It
  keeps its save/restore around each EVAL call, and that save/restore is what gives a nested
  EVAL the inheritance it needs.
- `array_share_active` is refiled as `lexicals` (a gate on the `=`-array-share markers). It
  stays a direct field, because the `SetLocal` fast path reads it.

### E5. Order and accounting

1. Refilings with no code change: `array_share_active` to `lexicals`.
2. E2 (`ACCESSOR_REF` bit).
3. E4: the `trait_capture` holder, then `pending_eval_context_routine` into `EvalState`.
4. E3: `SlotCoherence`, one PR (fields move, methods keep their names).
5. E1, in slices from the narrowest call path to the widest: `static_call_args` +
   `literal_native_args` + `skip_constraint_recheck`; `raw_invocant`; `lvalue` + `rw_return`;
   `arg_sources` + `arg_source_slots`; `callsite_line` last, because the JIT clears it at a
   fixed offset (`vm_jit_layout`).

Each E1 slice is on the call path, so it reports a `bench-det` A/B (perf-tuning skill) in its
PR. A slice that slows a call-dominated row by more than 1% is not merged as it is.

Expected result: 68 to 48 direct fields, and `handoff.txt` empty. After that, D4's "handoff"
category has no members, and the ratchet file can be deleted.

## Consequences

- D3 is complete when these slices land. No `pending_*` side channel remains on `Interpreter`.
- The binder's signature grows by one `&CallSite` argument. Call paths that build no call-site
  facts (internal calls from built-ins) pass `&CallSite::NONE`.
- Group 2 stays as state until the single-store work removes it. The field count does not reach
  its floor through this ADR alone.
- The leak class D3 named goes for group 1 by construction (a stack value cannot outlive its
  call) and for group 2 through E3's frame-depth tagging.

## Alternatives considered

- **Convert all 23 to parameters (D3 as written).** Rejected: group 2 entries are produced by
  user code and outlive the producing call, and group 3 spans user code. Threading them would
  add a parameter to every call and return path for state that is not an argument, and
  retain-on-miss (`pending_caller_var_writeback`) cannot be expressed as a return value at all.
- **One parameter per call-site fact.** Rejected: nine new arguments on the hottest path, and
  every intermediate dispatch function would forward each one.
- **Put the call-site facts on `VmCallFrame`.** Rejected: a frame is pushed after dispatch has
  already resolved the candidate, but multi dispatch reads `literal_native_args` and the
  constraint-recheck flag before then. Several light call paths push no frame at all
  (ADR-7565).
- **Leave group 2 in `handoff.txt`.** Rejected: it keeps a category whose rule (become a
  parameter) the fields cannot follow, so the ratchet would describe a plan nobody can carry
  out.

## Open questions

- `rw_return_context` is OR-ed into the current value (`|=`), so a nested call can inherit it,
  but `vm_call_named` resets it to `false`. The E1 slice must decide from the tests whether
  inheritance is intended (copy the caller's flag into the nested `CallSite`) or an accident.
- Built-ins that read argument names (`dd`, `map`, `grep`, `classify`, `=:=`) need the
  `CallSite` from the built-in dispatcher. If that dispatcher's signature turns out to be too
  wide to change in one slice, a narrower interim form is to pass only `arg_sources` to it.
