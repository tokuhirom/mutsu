# ADR-23021: A plain sub call answers its probe chain once per site and world epoch

- **Status**: Accepted (tokuhirom, 2026-12-22)
- Date: 2026-12-22
- Issue: [#23021](https://github.com/tokuhirom/mutsu/issues/23021), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application benchmarks) and
  the rakupp suite
- Builds on: [ADR-0066](0066-call-dispatch-inline-cache.md) (the `call_ic` direct-mapped slots
  and their epoch), [ADR-19288](19288-native-int-num-kernels.md) (native kernels),
  [ADR-0110](0110-typed-resolved-ir-for-statically-typed-routines.md) (TRIR bodies)
- Related: [ADR-22989](22989-specialized-bodies-to-native-code.md) §1.2 and §5, which leave the
  call floor outside compiled bodies to this work; #14633 (closed; its rows went below rakudo).

## Context

A positional sub call from code the specializing tier does not compile (the mainline, a `for`
body, a block) costs about 1,080 instructions in the call op. Measured on main 004effb5 (profiling
build, callgrind slope, `for ^$N -> $i { $acc = f($i, 1) }`, `sub f($a, $b) { $a + $b }`):

| piece | Ir per call |
| --- | --- |
| the native kernel body itself (`run_kernel` and its code) | ~48 |
| `exec_call_func_preamble`: lexical routine, frame-activation `&name`, static-outer latch, `callsame`/`nextsame`, two `Symbol::flags` reads (36), qualified-name visibility, `IncrementOp` name, empty-signature proto set | 175 |
| `name_caches_skipped` (`is_unit_scoped_routine_sym` 56, `&`-param and EXPORT override sets) | ~60 |
| generation check, `current_package_sym`, `call_ic` probe | ~40 |
| per-argument scan: junction, callsite-line Pair, `bound_proxy` (48) | ~70 |
| `kernel_for_call`: enable and disabled flags, arity, recursion self-name checks, `USER_INFIX_DECLS`, `any_routine_rewrapped` (34) | 123 |
| stats atomics, argument unwrap, `fresh_kernel_ctx`, truncate, push, `apply_pending_rw_writeback` | ~120 |
| `exec_call_func_site` and `exec_call_func_op`: `sync_source_line`, owed-argument check, `await` arming, `sync_world_wraps`, `sync_world_tokens`, `index_assign` name check, op decode | ~150 |
| the JIT helper `call_func` and the interpreter re-entry | ~100 |

A TRIR body (`sub g($a, $b) { $a ~ $b }`) pays the same probes before `try_call_trir`.

Each probe depends on one of three things:

1. **The site's code and op**: whether the code declares a lexical routine of that name, the
   name's NQP-op and atomic-helper flags, whether it is qualified, an increment operator,
   `callsame`/`nextsame`, the internal index-assign name, and whether the call has named or
   slipped arguments. None of these changes after the code is compiled.
2. **The world**: the `&`-parameter shadow set, the EXPORT `&name` override set, unit-private
   routines, the empty-signature proto set, wraps, world tokens, user infix declarations, scope
   routine prototypes, the static-outer latch, and what the name resolves to. These change only
   when a program declares, wraps, imports, or EVALs something.
3. **The running frame and arguments**: whether the current frame's activation binds `&name`
   (`chain_has_static_link`), whether a parked task is active, and the argument values
   (junction, Pair marker, Proxy, unboxable Int).

Only group 3 has to be asked per call. Today every call re-asks groups 1 and 2 as well.

## Decision

### D1. A per-site static verdict

When a `CompiledCode` is finished, the compiler computes, for each `CallFunc`, one `plain_site`
bit: no lexical or block-lexical routine of that name in this code, no NQP-op or atomic-helper
flag on the name, the name is not qualified, not an increment operator, not
`callsame`/`nextsame`, not the index-assign name, and the call has no named and no slipped
argument, and the op owes no arguments (`static_arg_types.owed_arg_consumer()` and
`owed_arg_result()` are both false, so `settle_owed_call_args` has nothing to do). The bit also
requires that the name is not a lexical routine of **any enclosing scope the compiler sees**:
a `my sub f` in an outer block, routine or closure body, not only in this code's own
`lexical_routines`. The bit lives in the op's `CallSite` data, so reading it costs one load. A
site without the bit takes today's path, unchanged.

A `call_ic` slot is keyed by name, package and `fns_id`, so sites in different scopes share it.
A verdict filled at one site therefore only says what the *global* name resolves to; whether the
name is lexically shadowed at another site is that site's own question, answered by its D1 bit
(compile-time scopes) and by D3's per-call `chain_has_static_link` check (a frame that EVAL or an
activation capture gave a runtime `&f` binding). A site that sees a lexical `my sub f` never has
the bit, so it never reads a plain verdict that another site recorded.

### D2. The world verdict lives in the `call_ic` slot, under one epoch

A `call_ic` slot (ADR-0066) gains a `plain` field. It holds `Kernel(KernelInfo)`, `Trir` or `None`.
The slow path fills it only after it has itself routed a call to that target and answered every
group-2 probe "nothing special":

- the name is in none of the shadow, override, unit-private or empty-signature proto sets;
- the name is not wrapped;
- there is no user infix and no scope routine prototype;
- the static-outer latch is not set;
- for a kernel, the self-name and package checks of `kernel_for_call` pass.

Every change to those inputs bumps `pos_light_ic_epoch`. That covers:

- inserting into any of the four sets;
- a wrap generation change (already seen by `sync_world_wraps`);
- a world-token replay;
- a `USER_INFIX_DECLS` increment;
- a scope prototype being pushed;
- the static-outer latch being set;
- a resolution generation change (already bumps it).

The epoch thereby becomes the single "call world" stamp. The slot already compares name,
package, `fns_id` and epoch, so a stale verdict cannot be read.

The interpreter keeps one `call_world_seen` counter. The atomic sources (wraps, world tokens,
`USER_INFIX_DECLS`, the static-outer latch) are compared against it at the front, with one load
each, and bump the epoch when they differ. This is what `sync_world_wraps` and
`sync_world_tokens` already do; they move from the call op to the front.

### D3. The plain front

At the start of `exec_call_func_site`, for a `plain_site` op, the VM continues on the front only
when every one of these holds:

- the slot hits with a `plain` verdict;
- no parked task is active (`task_park.active` is empty), so `arm_task_root_await` has nothing to
  arm; with a parked task the call takes today's path, which arms it;
- the current env has no static link (`chain_has_static_link` is false);
- one fused pass over the arguments finds no junction, Pair marker or Proxy.

It then runs the target directly:

- **a kernel** takes the Int-unwrapped arguments, as `try_call_kernel` does;
- **a TRIR body** goes to `try_call_trir`.

Then it pushes the result and applies the pending rw write-back. `sync_source_line` stays, so
errors still report the call's line.

A decline anywhere touches nothing: an argument that is not an Int, a kernel bail, a TRIR
decline, or the kernel's disabled flag. The site then continues into today's
`exec_call_func_op`, so every behaviour outside the front is the existing one.

The kernel statistics counters move behind the `MUTSU_VM_STATS` check, as the other VM counters
already are.

### D4. Checking and turning it off

- **Debug builds.** On every front hit, the VM evaluates the group-1 and group-2 predicates of
  today's path as pure functions and asserts that none would have routed the call elsewhere.
  These are the predicates of `exec_call_func_preamble`, `name_caches_skipped` and
  `kernel_for_call`, the owed-argument check and the `await` arming check of
  `exec_call_func_site`, and `lexical_routine_at` for the site's code. A missed epoch bump fails there, under t/ and the roast whitelist, instead of
  calling the wrong routine.
- **Off switch.** `MUTSU_PLAIN_CALL=off` sends every site down today's path.

### Out of scope

The loop around the call costs another ~870 instructions per iteration, and it needs separate
work. Where it comes from:

- The JIT'd loop body returns to the interpreter for the call (`run_for_body` and
  `enter_settled_range`, ~200).
- `$i` is rebound by name each iteration (`rebind_sym`, 120).
- `$acc =` goes through `set_local_lean` and `check_read_only` (224).

These are recorded on #23021. Calls from specialized bodies to each other are ADR-22989's.

## Expected result

| shape | today | after D1-D3 (estimate) |
| --- | --- | --- |
| `f($i, 1)` call op | ~1,080 | 300-400 |
| `f($i, 1)` per iteration (with the loop) | 1,946 | 1,200-1,300 |
| `g($i, 1)` per iteration | 4,210 | 3,400-3,500 |

`f` is already faster than rakudo (213 ms vs 615 ms per 1M calls). rakupp (41 ms) inlines the
body, and reaching it needs ADR-22989's inlining plus the loop-side work. This ADR takes about a
third off every plain sub call from uncompiled code, and that shape is everywhere: module
mainlines, `for` bodies and test files.

## Risks

- **A missed epoch bump** calls a stale target after a program wraps a routine, shadows a name
  or EVALs a routine of the same name. D2 enumerates the inputs, and D4's debug assertion
  re-derives them on every hit. The verdict is only ever filled from a call the slow path itself
  just made.
- **Threads.** The `call_ic` slots are per interpreter. The atomic world sources are read with the
  same orderings `sync_world_wraps` and `sync_world_tokens` use today.
- **Code size.** The front is one small function. ADR-22730's footprint ratchet will show whether
  it grows the hot code.

## Alternatives considered

- **Per-site atomic slots in `CompiledCode`.** These would also skip the name hash in `call_ic`.
  But `CompiledCode` is shared between threads, and its slots would need atomics and their own
  invalidation. `call_ic` is already one masked load per call.
- **Shave each probe in place** (for example, one `Symbol::flags` read instead of two). That is
  worth 100-200 instructions at most, and it leaves the chain as long as it is.
- **Compile mainline loops with the specializing tier.** That is ADR-22989's direction for hot
  bodies. It does not cover a cold mainline, a test file, or a call whose body the tier declines.

## Tests

Each test is compared with rakudo:

- `&f.wrap` between two calls from the same site;
- a `my &f` declared after a call site has run (frame activation);
- two sites calling `f`: one at top level (fills the slot), one inside a block or closure whose
  outer scope declares `my sub f`, called alternately;
- `EVAL 'sub f { ... }'` redefining the target;
- an imported EXPORT `&name` override;
- a `callsame` inside a wrapped routine;
- a junction, a Pair and a `CArray` element (Proxy) as arguments;
- a kernel bail (overflow into a big Int) on a front hit;
- an error inside the callee, checking the reported line.
