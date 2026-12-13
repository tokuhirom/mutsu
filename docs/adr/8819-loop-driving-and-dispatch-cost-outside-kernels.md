# ADR-8819: Interpreter loop and dispatch cost outside the kernels — a JIT driver for condition loops, a fused loop test, and a measured single-level dispatch

- **Status**: Proposed (2026-12-14)
- **Issue**: [#8819](https://github.com/tokuhirom/mutsu/issues/8819)
- **Related**:
  - [ADR-0004](0004-jit-strategy.md) §2.5 J0 (threaded dispatch frozen) and
    [ADR-0006](0006-baseline-interpreter-optimizations.md) §3.2 (quickening rejected). Both stay
    as they are (§5).
  - [ADR-19288](19288-native-int-num-kernels.md): native loop and sub kernels. This ADR is about
    the loops and ops that a kernel declines.
  - #19537: the JIT loop driver for int-range `for` loops, which D1 extends to condition loops.
  - [#8823](https://github.com/tokuhirom/mutsu/issues/8823): native code generation and a
    register IR. Neither is part of this ADR.

## 1. Context

### 1.1 #8819's metric is retired

#8819 was filed in 2026-09 with "~860 machine instructions per bytecode opcode" and a close
condition of "under 100 Ir per executed opcode" on
`sub go() { my int $i = 0; my int $n = 300000; while $i < $n { $i = $i + 1 }; $i }`.

The maintainer judged on 2026-12-14 that Ir per opcode is not a meaningful goal in itself. This
ADR replaces it with per-iteration cost and benchmarks (§4). The issue's own loop is no longer an
interpreter workload either. Since PR #22102, that `int` loop runs in the ADR-19288 loop kernel at
under 1 ns per iteration (rakudo 2026.11: ~13 ns). The same loop over untyped `my $i` already
did before that PR.

What #8819 found is still worth acting on, but in a narrower place: the code a kernel **declines**.
A loop that calls a method, touches an object, or does anything outside closed Int/Num arithmetic
still runs op by op.

### 1.2 Where a declined loop's time goes

Measured on `main` @ `feb8463e1` (release, 4-core container, callgrind total minus the `$n = 0`
run). The reference loop calls a method, so the kernel declines it:

```raku
sub go() { my $i = 0; my $x = 0; my $n = 200000;
           while $i < $n { $i = $i + 1; $x = $x.succ }; $x }
```

That is ~12 ops per iteration (`GetLocal` ×4, `CheckReadOnly` ×2, `SetLocal` ×2, `LoadConst`,
`NumLt`, `Add`, `CallMethodMut`). Wall clock is ~118 ns per iteration, against rakudo's ~238 ns.
So the interpreter is not behind rakudo on this shape. The costs below are constant factors that
every declined loop and every interpreted op pays.

**JIT on (the default): ~1,970 Ir per iteration.** About 690 of those drive the loop rather than
running its body. `WhileLoop` calls `run_range` once for the condition and once for the body on
every iteration (`vm_control_ops.rs`, `exec_while_loop_op_inner`), and each call pays the
range-entry path again:

| per iteration, self cost | Ir |
| --- | ---: |
| `exec_while_loop_op_inner` (inlined into `exec_ops_group_11`) | ~135 |
| `vm_jit_loop_driver::enter_settled_range` | ~133 |
| `vm_jit::try_enter_range` | ~113 |
| `run_range_polled_inner` + `run_range_polled` | ~122 |
| `finish_native_range` | ~42 |
| the loop test: `mark_failure_handled_on_stack` + `eval_truthy_impl` + `Value::truthy` | ~125 |
| `Vec::truncate` of the iteration's stack base | ~23 |

The stores are the other large item: `set_local_lean` (~178 Ir per store) plus
`read_only_check_clear` (~96 Ir per iteration).

**JIT off: ~3,690 Ir per iteration, ~300 Ir per op.** The three dispatch layers by themselves,
`run_range_from` (~36), `exec_one_dispatch` (~32) and `exec_one_dispatch_full` (~35), cost
**~103 Ir per op** before any op body runs. The layers are:

- `run_range_from`: the per-op poll test, `exec_one`, and the error check.
- `exec_one_dispatch`: the per-op diagnostics byte, `alloc_scope_dyn!`, and
  `exec_one_front`'s thin-op `match` plus the per-op `current_code` store.
- `exec_one_dispatch_full`: `route_op` matches the opcode again to choose a group, and the group
  matches it a third time.

## 2. Decision

Four independent slices. Each one lands on its own measurement, and none depends on another.

### D1. A JIT loop driver for condition loops

Extend the #19537 loop driver from int-range `for` to `while` / `until`, `loop (;;)` and
`repeat`. When both the condition range and the body range compile, they compile together into
one native function. That function runs the condition, the test and the body, takes the back-edge
poll at the end of the body, and loops without returning to `exec_while_loop_op_inner`.

The driver keeps the per-iteration duties the interpreter loop has today, and declines whenever
one of them needs the interpreter:

- **Declines:** `collect`, `isolate_topic`, `state` locals, a body with DESTROY release slots, or
  a gather resume marker. These are the same conditions under which the loop kernel already
  declines.
- **Runs at the back-edge:** truncating the stack base, and the pending-DESTROY probe.
- **Leaves native code:** `next` / `last` / `redo` and every other error come back as the
  driver's status, and the interpreter loop handles them exactly as now. This keeps ADR-0004
  §2.3's rule: no resume in the middle of native code.

The expected saving is the range re-entry rows of §1.2, roughly 400–450 Ir per iteration, or
about 20–25% of the reference loop.

### D2. A fused loop test

When the condition range ends in a numeric or string comparison op (`NumLt` … `NumNe`, `StrEq`
and kin), the compiler marks the loop so that its test reads the comparison's `Bool` directly.
That skips `mark_failure_handled_on_stack` and `eval_truthy`, which only matter for a value that
might be a Failure or carry a user `Bool` method. A comparison op returns a plain `Bool` unless a
user `infix:<…>` overrides it, so the fused test is guarded by `USER_INFIX_DECLS == 0`, the same
guard the kernels use. If that guard is false, the loop takes today's path.

Expected: ~100 Ir per iteration on both the interpreted path and the D1 path.

### D3. Single-level dispatch, prototyped and measured before it is adopted

Fold the three layers into one per-op `match` inside the range loop:

- Hoist the per-op diagnostics byte and the `current_code` store to range entry. A range runs
  either the plain loop or a diagnosed copy, decided once.
- Inline the thin-op front into the loop's own `match`.
- Let the remaining arms call their groups directly, without `route_op` matching again.

This is the riskiest slice. #14287 and #12151 both found that frame size and inlining in this
path move whole benchmarks by several percent in either direction. So it is adopted only if a
prototype shows **≥ 30% less dispatch self cost per op** (§1.2's ~103 Ir) **and no `bench-det`
row worse than +2%**. Otherwise it is recorded here as tried and dropped.

### D4. Read-only check elision for plain local stores

A `CheckReadOnly` before a `SetLocal` to a slot that this chunk declares as plain `my $x` is
redundant while no `:=` binding can have made the slot read-only. The compiler already knows
whether the chunk binds the slot. Binding from outside the chunk (`EVAL`, `MY::` / pseudo-stash
writes) is the case the existing `LOCAL_READ_SPOILERS` counter tracks for local reads
(`vm_jit::local_read_unspoiled`). D4 reuses that pattern: elided at compile time, guarded at run
time by the spoiler count.

Expected: ~50 Ir per elided check. It comes after D1 and D2, and only if the reference loop still
shows `read_only_check_clear` above 3%.

## 3. Consequences

- D1 and D2 are local: one driver, one compiler mark. They speed up every condition loop that a
  kernel declines, which covers most real `while` loops (I/O, parsing, object work).
- D3 touches every interpreted op. Its gate is strict because a regression there is spread across
  everything, and so is hard to find later.
- None of these changes the bytecode a loop compiles to, except D2's mark and D4's elided check.
  So precompiled caches need only the usual `CACHE_FORMAT_VERSION` bump for D2 and D4.
- Behaviour must not change. `next` / `last` / `redo`, labels, `when` in a loop body, `LAST` /
  `NEXT` phasers and gather suspension inside a `while` keep their current tests. Each slice adds
  t/ coverage for the declines it relies on.

## 4. How success is measured

#8819's Ir-per-opcode target is replaced by:

1. The §1.2 reference loop, JIT on: **≤ 1,300 Ir per iteration** after D1 and D2 (from ~1,970).
2. JIT off, dispatch self cost per op: recorded before and after D3. D3's adoption gate is in D3.
3. `scripts/bench-det.sh`: no row worse than +2% for any slice.

#8819 closes when D1 and D2 have landed and item 1 holds, or when one of them is recorded here as
tried and dropped with its measurement. D3 and D4 are optional follow-ups under this ADR and do
not keep #8819 open.

## 5. Alternatives considered

- **Threaded dispatch / computed goto** (ADR-0004 J0, frozen). Stable Rust has no guaranteed tail
  calls (`become` is unstable), so a portable threaded interpreter means `unsafe` function-pointer
  tables and losing the inlining the current `match` gets. D3 captures most of the layer cost
  without that. The freeze stays.
- **Quickening / runtime opcode rewriting** (ADR-0006 §3.2, rejected). D2 and D4 decide at
  compile time with a cheap run-time guard. Nothing rewrites code at run time, so the
  resume/re-entry and concurrency concerns of §3.2 do not arise.
- **A register IR** (#8823). By #8819's own decomposition it buys ~1.7x, at the price of
  rewriting the compiler and VM. It is not justified while the measured costs are loop driving
  and dispatch layers.
- **Flattening `WhileLoop` into plain jumps in the bytecode.** That would also remove the range
  re-entry, but it moves the loop's `next` / `last` / `redo` handling, stack-base truncation and
  gather resume into a new exception table, and it changes precompiled bytecode. D1 gets the same
  per-iteration saving on the default (JIT) path without touching the bytecode. It can be
  reconsidered if the JIT-off path ever matters on its own.
- **Doing nothing.** On the §1.2 reference loop mutsu is already ~2x faster than rakudo. D1 and
  D2 are cheap enough to be worth it on their own. D3 has to earn its place through its gate.

## 6. Open questions

- Whether D1's driver should also cover the `for` loops over lists that the int-range driver
  does not take. Leave that to a later slice, once D1's driver exists.
