# ADR-15530: The block literal of `.protect` is compiled in place and runs under a lock region

- **Status**: Accepted (maintainer decision 2026-12-25; proposed 2026-12-25); Amendment 1 Accepted (maintainer decision 2026-12-25)
- Date: 2026-12-25
- Issue: [#15530](https://github.com/tokuhirom/mutsu/issues/15530)
- Related: [ADR-21132](21132-method-rows-end-state.md) (the `Lock.protect` row and
  its frame path), [ADR-0076](0076-bare-block-lowering-and-block-scope-opcodes.md) (block opcodes),
  [#23763](https://github.com/tokuhirom/mutsu/issues/23763) and
  [#23764](https://github.com/tokuhirom/mutsu/issues/23764) (wrong answers of today's path)

## Decision question

Should `EXPR.protect: { BODY }` compile `BODY` into the enclosing code, as `do { BODY }` does, and
run it between an acquire and a release of the lock, instead of building a closure on every call
and then running that closure's code in the caller's frame?

| | In place (proposed) | Today |
| --- | --- | --- |
| the block | ops of the enclosing chunk | a closure built per call, whose captured env the call never reads |
| the block's variables | the enclosing slots themselves | copied in by name, copied back by name |
| `$l.protect: { $x++ }` | 7.0k Ir | 24.6k Ir |
| code that is not a literal, or a receiver that is no plain lock | today's path | today's path |

## 1. Context

### 1.1 The cost

`Lock.protect` with a block literal is the way modules guard an attribute. In the modules under
`modules/`, 47 of 59 `.protect` calls pass a literal. An uncontended call costs about twice
rakudo's. `LLM::Chat`'s `t/39-response-terminal-state` spins on `$!state-lock.protect: { $!done }`,
which is how the cost was found (#15530).

Eight slices since November took the call from 25k to about 21k instructions, and the notes on the
issue agree that no local slice reaches the close condition (1.5x rakudo). The cost is the shape of
the call:

- a closure is built and dropped, with its capture (4k to 9k Ir), although
  `exec_protect_block_inline` then runs the block's code in the caller's frame and does not read
  the capture;
- the caller's slots are copied, captured names are seeded into the block's slots and into the env
  by name, and written back by name afterwards;
- the call itself goes through the method-call ladder.

### 1.2 The wrong answers

`exec_protect_block_inline` re-creates, by hand and by name, what the compiler already does for a
block that is compiled in place. Its history is a list of bugs in that re-creation (#16881, #14867,
#15625, #18126), and two are open now (#23763): a `state` variable in the block survives from one
evaluation to the next, and a `when` in the block skips the statements after the call.

### 1.3 The measurement

A prototype added one opcode around the existing `do { }` lowering. Release builds of the same
commit; instructions are callgrind slopes over 4,000 calls, times are the best of three runs of
200,000 calls on a 4-core container.

| case | today | prototype | rakudo 2026.11 |
| --- | ---: | ---: | ---: |
| `$l.protect: { $x++ }` in a loop | 24.6k Ir, 2.8 us | 7.0k Ir, 0.69 us | 1.6 us |
| method `{ $!l.protect: { $!x++ } }` | 35.7k Ir, 4.3 us | 19.6k Ir, 2.0 us | 1.5 us |
| method `{ $!l.protect: { $!done } }` | 35.5k Ir, 4.2 us | 15.5k Ir, 1.5 us | 1.8 us |

A method that does only `$!x++` costs 13.9k Ir, so in a method most of what is left is the method
call and not `protect`. The first case is 0.44x rakudo, against a close condition of 1.5x.

With the prototype on, all 91 files under `t/` and all 7 whitelisted roast files that call
`.protect` pass, and #23763's two answers match raku.

The other half of the issue's close condition is already met. `LLM::Chat`'s
`t/39-response-terminal-state` finishes in 48 s today and in 42 s with the prototype, against the
sweep's 240 s limit (one run each; rakudo takes 18 s). Most of what is left there is `start` and
object construction, not `protect`.

## 2. Decision

### D1. The region opcode

The compiler lowers a call to

```text
<receiver>
ProtectRegion { body_end, end }
  <BODY, lowered as a value-position source block, as do { BODY }>
body_end:
  <build the closure>; CallMethod protect      (receiver still on the stack)
end:
```

`ProtectRegion` looks at the receiver on the stack:

- **It is a plain lock** (D3): pop it, acquire the lock, run `body` with `run_range`, release the
  lock, decontainerize the value the block left, and go on at `end`.
- **It is anything else:** leave it on the stack and go on at `body_end`, which is an ordinary
  method call. The receiver expression is evaluated once on both paths.

### D2. What is admitted at compile time

The call is written `.protect`, without a `.?`/`.*`/`.+` modifier and not quoted, and has exactly
one argument, a bare block literal without a signature. `-> { ... }` and `sub { ... }` are not
admitted: a `return` in a `sub` belongs to it.

A block is not admitted when in-place code cannot stand in for a closure call:

- it uses a placeholder (`$^a`, `@_`, `%_`): it needs an argument, and rakudo's error comes from
  the call;
- it names something that can see the frame that is no longer there: its own code object
  (`&?BLOCK`), `callframe` or `callframes`, a pseudo-package (`MY::`, `LEXICAL::`, `OUTER::`,
  `CALLER::`, `CALLERS::` and their kin), or `EVAL` / `EVALFILE`, called as a function or as a
  method (`'...'.EVAL`);
- it holds a `take` outside a nested `gather`. A lazy pull that suspends inside a scoped block does
  not resume correctly, neither on today's path nor in a `do` block (#23764). The prototype changed
  which elements are lost, so such a block stays on today's path until that issue is fixed.

The second group is refused out of caution. The prototype admitted all of it, and every form
answered as today's path does:

| in the block | prototype against today | against rakudo |
| --- | --- | --- |
| `MY::`, `LEXICAL::`, `EVAL`, `.EVAL`, `EVALFILE` reading a variable | same | same |
| `'OUTER::<$v>'.EVAL` with a `$v` in the block | same | both find nothing, rakudo finds the outer one |
| `callframe` or `CALLER::` in a *routine the block calls* | same | the frame lists differ from rakudo's, today and after |

The last row cannot be seen at compile time, so it is not refused. It needs no rule, because
today's path has no frame for the block either.

A refused block compiles exactly as today. The list is one function over the AST, a `Visit`
implementation (ADR-0137).

### D3. The run-time check

The receiver is a plain lock when it is a defined instance whose class is exactly `Lock` or
`Lock::Async`, and no user code comes before the built-in method. A subclass, a mixin, an augmented
class and a wrapped `protect` all take the ordinary call. The second half is the question
`native_lever_a_user_override_sym` already answers for the other native lanes, so there is one
definition of it. The prototype left this check out and answered `1` for a wrapped `protect`; the
implementation needs the test that shows it.

### D4. Acquire, release and unwinding

Acquire and release are the ones `lock_protect_with` uses, moved into one helper that both paths
call: the acquire, `enter_critical_section`, the body, `leave_critical_section`, the release. The
body's errors, `return`, `next`, `last`, `redo` and exceptions are all an `Err` from `run_range`, so
the release runs on every one of them and then the `Err` continues. The release is in a drop guard, so
it also runs when a Rust panic unwinds through the body. Today's path does not do that.

That rests on no code leaving the region by a jump. It holds in each place that could make one:

- **The compiler** emits `Next`, `Last`, `Redo` and `Return` opcodes for these statements and never
  a jump to the loop's or the routine's end. The dispatcher answers the first three with an `Err`,
  and `Return` through `exec_return_site`, also an `Err`. The only jumps in a region's body are
  those of the body's own `if`s and loops, which stay inside it. This was checked in the bytecode of
  a region inside a `for`, a `while` and a C-style `loop`.
- **The JIT** compiles `Return` to a helper whose error status leaves the native code, and does not
  accept `Next` / `Last` / `Redo` in a range. In stage 2 the region is a call to a helper that runs
  the body with `run_range`, as `BlockLocalScope`'s is, so the body's exits come back to the helper
  as an `Err` before the native code sees them.
- **The specializing tier and the loop kernels** do lower `next` and `last` to branches. Both work
  from a closed op list that does not hold the region, so they refuse the enclosing body.

The rule this ADR sets for later work: a tier that learns the region must not turn a `next`,
`last`, `redo` or `return` inside it into a branch out of it, unless it emits the release on that
edge.

`LEAVE`, `KEEP` and `UNDO` phasers, and the restore of `temp` and `let`, run when the block ends,
inside the region and before the release, as in rakudo.

### D5. Waiting inside the region

A block may `await` or run a `react` while it holds the lock, a `Lock` as well as a `Lock::Async`.
The lock stays held for the whole wait, and the release happens on the thread that acquired it.
`await` in a `start` body can park the task and resume it on another thread, but
`await_park_target` refuses to park inside a critical section, for this very reason. The region
enters one with `enter_critical_section`, as today's path does, so an `await` in it blocks its
thread.

The prototype was run for both classes: a second thread does not enter while the first waits on a
promise, 20 tasks that each read a counter, await a timer and write it back count to 20, and a
`react` in the block completes. All answers equal rakudo's.

### D6. Shared variables

The block's code reads and writes the enclosing variables the same way as the statement
`$l.lock; BODY; $l.unlock` does today. The seeding and write-back of `exec_protect_block_inline`
have no counterpart here, because there is no second frame to copy between. A variable that another
thread's closure captures is in a shared cell because of *that* closure, and the region reads the
cell. `enter_critical_section` still pulls in what an earlier holder committed.

### D7. The other callers keep the old path

`exec_protect_block_inline` stays for a block that reaches `protect` as a value and belongs to the
calling frame. Once literals no longer arrive there, whether that case is still worth an inline run
is measured, and if it is not, the function is deleted and the block is called as a closure. That
would remove the by-name copying of section 1.2 for good.

## 3. Consequences

- `protect` with a literal gets the semantics of a block in place, which `do { }` already has and
  tests already cover. #23763 is fixed by it. So is a `let` in a block that ends in `Nil`: today it
  keeps the new value, in place it is restored, as in rakudo.
- Two differences from rakudo stay as they are today and are not part of this decision: `UNDO` does
  not run for a block left by `return`, and `once` runs once per program instead of once per clone
  of the block.
- The body is compiled twice, once in place and once as the closure of the fallback. Inside the
  fallback copy a nested `.protect` literal is not lowered as a region, so nesting costs a factor of
  two and not two to the depth.
- The fallback's closure still counts as a capture in the compiler's analyses, so the enclosing
  routine is not promoted to a lighter frame by this change. The measured gains already include
  that.
- A backtrace taken in the block shows the block's own frame, which today's does not, and still no
  `protect` frame, which rakudo's shows.

## 4. Risks

| risk | answer |
| --- | --- |
| a lock is left held after an unusual exit | the release is in a drop guard; tests for `return`, `next`, `last`, `redo`, `die`, a resumed warning and a nested acquire, each followed by an acquire from another thread, with the JIT on and off |
| the lock is released early, or by another thread, when the block waits | D5; tests for `await` and `react` in the block, for `Lock` and `Lock::Async`, in a `start` body and in the main program |
| the end of the block is not the end of its scope | tests for `temp`, `let` (kept, undone, and undone by an exception), `KEEP`, `UNDO`, `LEAVE` and `ENTER` |
| a construct behaves differently without its own frame | D2 refuses the ones that can see the frame; the rest is `do { }`, which has the same problem to solve |
| lost updates between threads | the counter, hash, array and string tests over 4 to 8 threads ran correctly in the prototype; they become `t/` files, run repeatedly |
| the lowering is missed in the RakuAST frontend's copy of the rules | the region is chosen in the compiler from the `Expr`, after both frontends; `rakuast-frontend.sh eval-check` covers it |

## 5. Alternatives considered

- **Keep trimming today's path.** Eight slices gave about 15%. The closure and the copying are what
  is left, and they are the design.
- **Do not build the closure, but keep `exec_protect_block_inline`.** This saves the 4k to 9k Ir of
  the capture. It keeps the by-name copying, which is where the wrong answers come from, and needs
  the capture's side effects reproduced without a closure.
- **Let the specializing tier inline it** (ADR-22989 N5, ADR-23196). That tier compiles only hot
  bodies whose ops it knows, and it is no answer for the interpreter. The region is an op it can
  learn later.
- **A general inline for every method that takes a block literal** (`.map`, `.tap`, user methods).
  Those keep the block or call it many times. `protect` calls it exactly once, before it returns,
  and that is what makes running it in place correct.

## 6. Implementation

1. The opcode, the compile-time predicate, the run-time check and the shared lock helper, with the
   tests of section 4 and #23763's cases.
2. The JIT's range scan accepts the region with a step helper, as it does for `BlockLocalScope`, so
   that a compiled loop around a `protect` stays compiled.
3. The measurement and clean-up of D7.

The issue closes when the `protect` case is at or under 1.5x rakudo. Its other condition,
`t/39-response-terminal-state` inside 240 s, is met today (section 1.3).

## Amendment 1 (Accepted, 2026-12-25): the region stands only where the value is used

Found while implementing the ADR (PR #23838).

**What the ADR missed.** D1 decontainerizes the value the block leaves. But the result of a
`protect` call can be the variable the block ends with, in rakudo and in mutsu before this change:
`$l.protect({ $x })++`, `my $y := $l.protect({ $x })`, a raw argument, the end of an `is raw`
routine. Code in place leaves a value, so all of these broke. Two existing tests showed it:
`t/oo/method/raw-method-container-through-wrapper.t` and
`t/routines/dispatch/nextcallee-planned-candidate.t`.

**D2, added.** The compiler emits a region only where nothing but the value is used:

- a statement of its own;
- the right side of an assignment to, or an initialized declaration of, a `$` variable;
- the last statement of a routine that is not `is rw` or `is raw`;
- the operand of `return`, which hands back a copy (mutsu used to leak the variable there; rakudo
  does not).

Every other position gets the ordinary call.

**D7, decided.** `exec_protect_block_inline` is deleted, with its caches. It was the cause of the
wrong answers of section 1.2, so keeping it for the remaining positions would have kept them there.
Those calls now call the block as the closure it is.

**What it costs.** Wall time for 200,000 calls, startup included, two or three runs each:

| | before | after | rakudo |
| --- | ---: | ---: | ---: |
| `for ^$n { $l.protect: { $x++ } }` | 0.57-0.91 s | 0.15-0.24 s | 0.56-0.63 s |
| `return $l.protect({ $x++ })` | 0.73-1.07 s | 0.37-0.51 s | 0.51-0.57 s |
| `f($l.protect({ $x++ }))`, not in place | 0.77-1.03 s | 1.33-1.61 s | 0.49-0.57 s |

The last row is about 1.5 times slower than before (43k instructions a call against 27k).

**Rejected: compile the block's last expression as a container and use the region everywhere.** The
call sites that want a container also patch the ops of the call they have just compiled, so each of
them would have to learn about the region.
