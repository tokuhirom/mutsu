# ADR-23783: A fast path asks the routine or the container it uses, not a flag of the whole process

- **Status**: Proposed (2026-12-25)
- **Issue**: [#23783](https://github.com/tokuhirom/mutsu/issues/23783)
- **Related**: [ADR-0068](0068-cross-thread-container-writes-need-a-synchronized-store.md) and
  [ADR-18752](18752-in-range-element-stores-take-a-shared-lock.md) (container locks),
  [ADR-16595](16595-threads-reach-lexicals-through-their-captured-cells.md),
  [ADR-12875](12875-wrapped-and-method-object-calls-replay-the-call-plan.md),
  [#22598](https://github.com/tokuhirom/mutsu/issues/22598) and
  [#18020](https://github.com/tokuhirom/mutsu/issues/18020) (earlier cases of the same problem)
- **Timing**: implementation starts when performance work resumes.

## Context

About 60 process-wide flags are set the first time a program uses some feature and are never
cleared. They let a program that does not use the feature skip a check, which is good. Some of them
also switch a fast path *off* for everyone, which means that one use anywhere, in any module, makes
unrelated code slow until the program ends.

v2.0.0 release build, ns per operation, best of three:

| operation | before | after one `.wrap` of another sub | after one finished `start` |
| --- | ---: | ---: | ---: |
| sub call | 121 | 409 | 135 |
| method call | 332 | 945 | 356 |
| role method call | 76 | 1,016 | 75 |
| `@a[$i] = $v` | 12 | 9 | **2,022** (rakudo about 170) |
| `%h{$i} = $v` | 44 | 37 | 526 |

After a finished `start`, `@a.push` goes from 29 to 567 ns and `@a[$i]` from 4 to 87. Seventeen
other flags were triggered the same way and showed no difference on a mixed workload.

**Wraps.** `ANY_REWRAPPED` is set by any `.wrap`. Eleven places refuse a kernel, a loop kernel, a
specialized body or a JIT call site while it is set. Yet every `RoutineCell` already knows whether
it is wrapped itself (`has_wrappers`), and the VM already keeps a wrap generation.

**Threads.** `MULTI_MUTATOR_THREADS` is set by the first `start`. The fast element stores then
decline, and the store runs the general path (a stack sample taken after a finished `start` shows
`exec_index_assign_expr_named_op_inner`). They decline because an array without a cell can still be
aliased by another thread, for example through a parameter. The general path makes the write safe
with ADR-0068's stripe lock. An array captured by a closure is stored in 400 ns, five times faster
than a plain one, because ADR-18752 gave that case a lane of its own.

## Decision

**D1. The rule.** A process-wide flag may let code skip a check. It may not make a fast path
decline. When the flag is set, the fast path asks the object it is about to use, and declines only
for that object. A flag that breaks the rule needs a comment saying why no owner of the fact exists,
and the list of such flags is checked by `make checks`.

**D2. Wraps: a compiled body knows its callees.** A kernel, loop kernel, specialized body or JIT
call site that calls routines without checking them records their cells. Where it now asks the
process flag, it compares the wrap generation with the one it last saw. If they differ, it asks each
recorded cell once, then either stores the new generation or steps aside for as long as that callee
is wrapped. A running loop asks again at the points where it asks the flag today. Unwrapping makes
the body usable again. `method_name_ever_wrapped`, which works by method name, is replaced by the
cell of the method that was found.

**D3. Threads: take the lock instead of declining.** Once a second thread has existed, the fast
element store, push, delete and read take the container's stripe guard (exclusive for a change of
the structure or of a counted reference, shared for ADR-18752's in-range word store) around the
same write they make today. The fast path is a leaf that runs no user code, which is what ADR-0068
asks of a holder. The value that was displaced is dropped after the guard is released, since
dropping it may run `DESTROY`.

The by-name shared store no longer matters for these paths: ADR-16595 says a plain lexical never
uses it. So `is_thread_clone`, `shared_vars_active` and `atomic_lane_entries_exist` are asked only
for a name that can use it, which the compiler knows.

**D4. Loops may hold the guard for a stretch.** A loop kernel over one array may take the guard once
for a bounded number of iterations, if nothing in the loop calls out. This is a later step, taken if
D3 leaves loops too slow.

**D5. Other flags are changed when measured.** #18020 (`NON_EVAL_REFLECTIVE_SEEN`) is known to cost
and comes next. The rest are only brought under D1's rule.

## Expected gain

- After a `.wrap` elsewhere, calls cost what they cost before, plus one comparison.
- After a `start`, a plain store costs its present 12 ns plus an uncontended lock and unlock, some
  tens of ns. The estimate for the lock is not measured in this path.
- Worker threads gain the most: today every store in a `start` block takes the general path.

## Risks and how they are checked

- **A missed wrap.** A body that fails to record a callee would ignore a wrapper. Debug builds
  compare the recorded list with the cells actually called.
- **A data race.** D3 widens the code that writes under ADR-0068's lock. The stress harness of that
  ADR, the Miri jobs and `stress.yml` run on each step.
- **Deadlock.** A thread holds at most one guard, as today.

## Alternatives considered

- **Clear the thread flag when the last thread ends.** The value a finished thread left behind can
  be aliased, but with one thread left there is no one to race with. This fixes the case in the
  table and not the common one, where a worker pool or a timer stays alive.
- **A "shared" bit on each container, set when it becomes reachable from another thread.** The most
  exact answer and the cheapest check. It needs a barrier on every store into a shared container,
  since storing makes the stored graph reachable. D3 needs no such invariant; the bit can come later
  if the lock shows in profiles.
- **Recompile without the assumption after a `.wrap`.** The specializing tier could, but kernels and
  call sites have no such step.

## Open questions

- Whether `@a[$i]` reads by word can use the versioned snapshot of ADR-18637 instead of the shared
  guard.
