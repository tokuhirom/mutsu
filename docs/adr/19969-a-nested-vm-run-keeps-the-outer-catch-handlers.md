# ADR-19969: A nested VM run keeps the outer `CATCH` handlers, so `.resume` reaches a built-in's callback

- **Status**: Proposed (2026-12-02). Amends one consequence of ADR-0072, its nested-VM-run isolation; awaiting the maintainer's decision.
- Date: 2026-12-02
- Amends: ADR-0072 ("`.resume` reached from a *nested VM run* ... is not inline-resumable")
- Related: #19969 (ParaSeq hangs), ADR-0001 (Rust-stack-recursive VM), ADR-0077 (one shared slot stack)

## Decision requested

ADR-0072 runs every `CATCH` handler at the throw point. It exempts one case: a throw inside a *nested VM run* does not see the outer run's handlers. `with_nested_registers` clears `catch_handlers`, so such a throw unwinds as before. The nested runs are the `map`/`grep`/`first` callback loops, `EVAL`, and a `dies-ok { }` block.

**Should a nested run keep the outer handlers, swapping the outer run's registers back in while one of them runs, so that `.resume` continues the callback as in rakudo?** The cost is a new interpreter-owned stack of saved register sets, plus re-entrancy rules for running a handler from inside a nested run.

## Context

### What fails (#19969)

```raku
say (^5).grep({ die "x" if $_ == 2; True }); say "end";
CATCH { default { say "c"; .resume } }
```

| | output |
|---|---|
| raku 2026.11 | `c` / `(0 1 2 3 4)` / `end` |
| mutsu | `c`, then nothing |

What happens in mutsu:

1. `die` runs `try_catch_inline`, which finds no handlers: the nested run took them away.
2. The exception unwinds out of the grep loop.
3. The outer `CATCH` runs at the `.grep` call op (`op_raise_resumes_in_place` / `is_resumable_call_op`).
4. `.resume` makes the whole call yield `Any`, and the rest of the statement is abandoned.

ParaSeq 0.2.7 relies on this shape. It cues each batch with `cue :catch({ push $exceptions, $_; try .resume })`, so a `die` in a hypered `grep` never completes its batch, and `t/01-basic` hangs.

More shapes, measured against rakudo 2026.11:

| shape | raku | mutsu |
|---|---|---|
| `(^3).map({ die "x" if $_ == 1; $_ })` + resuming `CATCH` | `(0 1 2)` | `(Any)` / nothing |
| the same through `(^3).map(&f)` with a named `sub f` | `(0 1 2)` | `(0 1 2)` (no nested run) |
| `map` inside `map`, `die` in the inner callback | `((0 1) (0 1) (0 1))` | nothing |
| `EVAL q[die "x"; say "after"]` + resuming `CATCH` | `after` | skips `after` |
| `dies-ok { die "x" }` with an outer resuming `CATCH` | `ok 1`, outer handler silent | same |
| a handler that itself runs a `map`, then resumes | `h:0 2` / `(0 1 2)` | `h:0 2` only |

### How rakudo does it

Rakudo has no nested run. `map`, `grep` and `first` are Raku code in the setting (`Rakudo::Iterator`, `Seq`/`List` methods), and they call the block as an ordinary routine on the same MoarVM call stack.

`die` → `Exception.throw` → `nqp::throw` searches the dynamic scope for a handler frame. It runs the `CATCH` block **on top of the stack, without unwinding**. `.resume` returns from the throw, so `die` evaluates to `Nil`, and the callback and the iterator carry on.

`EVAL` is the same: the compiled unit is invoked as a routine within the dynamic scope. A `dies-ok` wraps its block in `try`, which handles first, so the outer `CATCH` never sees the exception.

### Why ADR-0072 isolated nested runs

A handler run inline rebuilds its installing activation from coordinates recorded at registration. `CatchHandlerEntry::installing_base` indexes `self.locals`, and `installing_call_depth` indexes `self.call_frames`.

`with_nested_registers` swaps both out: `locals.push_frame(0)` and `take(&mut call_frames)`. It also replaces `stack`, `upvalues`, `resume_ip` and the topic registers. Inside the nested run, the outer entries' coordinates point at the wrong frames, or past the end of the stack. Clearing `catch_handlers` was the safe default.

## Proposal

1. **Saved register sets live on the interpreter.** `with_nested_registers` pushes its saved registers onto `control.nested_runs: Vec<SavedRegisters>` instead of holding them only in its Rust frame, and pops them on exit. Nothing else changes for code that never throws. The registers are `stack`, the `locals` frame base, `call_frames`, `upvalues`, `resume_ip`, the topic state and so on.
2. **`catch_handlers` is not cleared.** Each `CatchHandlerEntry` records `nesting_level = control.nested_runs.len()` when it is pushed.
3. **Running an outer handler.** In `try_catch_inline`, an entry with `nesting_level < current level` is run after swapping that level's saved registers back in. That covers every level between the entry and the current one, outermost last. The swap is undone when the handler returns, whatever its outcome. The handler then sees exactly the frame it would have seen without the nested run. Its locals, call frames and env reconstruction (the 2026-09-29 amendment) are unchanged.
4. **Outcomes.** These are unchanged:
   - `Resumed` returns `Any` at the throw point, inside the nested run, so the callback continues.
   - `Handled`/`Raised` stamp and unwind as today. The unwinding leaves the nested run through its normal `Err` path, and the run's exit restores its registers as it does now.
5. **Opting out.** A nested run that must stay isolated pushes a catch marker (`push_catch_marker`), which stops the chain exactly as a `try` without `CATCH` does today. Candidates: the parse-time probes, and the `sub EXPORT` / trait runners that rakudo also runs outside the caller's dynamic scope. `dies-ok` / `lives-ok` need nothing new: their `try` is already a marker.

## Safety of swapping registers back in

- **Re-entrancy.** While a handler runs with level *k*'s registers swapped in, `control.nested_runs` is truncated to *k*. The truncated tail is set aside like `split_off` already does for `catch_handlers`, and restored afterwards. A `map` the handler itself runs opens a fresh nested run at level *k*, on top of the swapped-in registers, exactly as if the handler ran at level *k* to begin with. That covers the "handler that runs a map" row.
- **A throw inside the handler.** It sees only the handlers outside the running one, as ADR-0072 already arranges by splitting `catch_handlers`, and only the nested-run levels up to *k*. It cannot re-enter the suspended inner run.
- **Nested levels.** Several levels are swapped back to the entry's level in one step: only level *k*'s saved registers matter to the handler, and the levels above *k* are parked as a unit. The current inner registers, those of the throwing nested run, are parked the same way and restored before control returns to the throw point.
- **Operand stack.** The handler already runs on an isolated stack depth (`saved_stack` / `truncate`). With the outer `stack` swapped in, it pushes onto the outer stack and is truncated back before the swap is undone.
- **GC.** The parked register sets are reachable from `control.nested_runs` the whole time, so they need the same root treatment `with_nested_registers`' locals get today. This is the main implementation risk, and the GC root walk must cover the new vector.
- **Threads.** `control` is per interpreter, so per Raku thread. A cue's `:catch` handler (`control.cue_catch`) already runs at the throw point and is unaffected.

## Alternatives

- **A. Keep the isolation; special-case the cue `:catch` hang.** That does not fix plain `map` / `grep` with a resuming `CATCH`, and ParaSeq resumes from exactly that shape, through the scheduler.
- **B. Compile `map`/`grep` callbacks to run in the caller's VM loop, with no nested run.** This is the long-term shape, and rakudo's: the iterator is code on the same stack. It is a much larger change across every built-in that calls user code, and every other nested-run user would still need this ADR.
- **C. Record the outer coordinates relative to the saved state, without swapping.** The handler's env reconstruction reads `call_frames` and `locals` directly, so every reader would need a level-aware view. Swapping keeps those readers unchanged.

## Consequences

- `.resume` from a callback that a built-in calls continues the callback, matching rakudo. ParaSeq's resuming `:catch` completes its batch.
- `EVAL` code resumes at its own `die` too, matching rakudo.
- A nested run that relied on the isolation for correctness must push a marker. The implementation PR audits every `with_nested_registers` caller and lists the ones that do.
- The cost is a `Vec` push/pop per nested run, no more than `with_nested_registers` already does per field.

## Test plan

- `t/exceptions/resume-in-builtin-callback.t`:
  - `map`, `grep`, `first`, `.eager`, `.List`, a nested `map` in `map`, and `EVAL` with a resuming `CATCH`;
  - a handler that itself runs a `map` and then resumes;
  - a handler that throws (`die "y"`) inside the callback's resume chain;
  - `dies-ok`/`lives-ok` with an outer resuming `CATCH`, which stays silent;
  - a non-resuming `CATCH` (`default { }`), which still abandons the statement.

  Every row is checked against rakudo.
- The ADR-0072 suites: `t/exception-resume-cross-frame.t` and the `CONTROL`/`warn` resume tests.
- ParaSeq `t/01-basic.rakutest` passes with no hang. ParaSeq's other files show no new failures.
- The roast exception directories `S04-exceptions`, `S04-statements`, `S32-exceptions` and `S29-context` (for `EVAL`).
- A GC stress run with `MUTSU_GC_STRESS` over the new test, since parked register sets are new roots.
