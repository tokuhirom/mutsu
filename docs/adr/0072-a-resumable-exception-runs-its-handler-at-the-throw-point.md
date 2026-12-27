# ADR-0072: A resumable exception runs its `CATCH` handler at the throw point, not after unwinding

- Status: Accepted (Slices 1-3 implemented — see "Implementation status" and the 2026-09-29 amendment); amended 2026-09-25 to cover CONTROL (#9469); its nested-VM-run isolation is amended by ADR-19969 (a nested run keeps the outer handlers)
- Date: 2026-09-07
- Supersedes: none
- Related: ADR-0001 (Rust-stack-recursive VM), `docs/adr/0052` (a `when` clause produces its value on the stack)

## Context

`.resume` on a caught exception is supposed to hand control back to the statement
*after* the `die`, inside the dying routine's own frame, with every frame between
the `die` and the handler still live. mutsu only did this when the `die` and the
`CATCH` were in the **same** `CompiledCode`.

### What was measured (2026-09-07, `raku` vs `target/debug/mutsu`)

The ticket (`todo/deep/resume-does-not-return-to-die-call-site-in-nested-sub.md`)
claimed the existing mechanism was "built for CONTROL exceptions (`warn`), not for
an arbitrary `die`". Two of its three premises are wrong. The measured table:

| # | Shape | raku | mutsu (before) |
|---|---|---|---|
| 01 | `.resume` on a `warn`, 1 frame up | resumes | **resumes** |
| 14 | `.resume` on a `warn`, 2 frames up | resumes | **resumes** |
| 02 | `die` + `CATCH` in the same bare block | resumes | **resumes** |
| 17 | `die` + `CATCH` in the same *sub* body | resumes | **resumes** |
| 15 | `CATCH` that does not resume | block abandoned | **matches** |
| 11 | `fail` (no `CATCH` fires) | returns a `Failure` | **matches** |
| 03 | `die` 1 sub-frame below the `CATCH` | resumes | stops |
| 04 | `die` 2 sub-frames below | resumes | stops |
| 05 | `die` 3 sub-frames below | resumes | stops |
| 06 | `die` in a `for` loop inside a sub | resumes each iteration | stops |
| 07 | `die` in a nested `if`/block inside a sub | resumes | stops |
| 08 | `.resume` inside a `try {}` | `try` yields its tail value | yields `Any` |
| 09 | value of a resumed `die` expression | `Any` | never reached |
| 10 | user `Exception` subclass `.throw` | resumes | stops |
| 12 | `.resume` called twice in one handler | first wins, handler exits | stops |
| 13 | resume an exception an inner `CATCH` rethrew | resumes at the original `die` | stops |
| 16 | handler reads a `$*DYN` set inside the dying sub | sees the **inner** value | saw the outer value |
| 19 | handler vs. the dying sub's `LEAVE` phaser | handler first, then `LEAVE` | `LEAVE` first |

So: `die` + `.resume` already worked, and `warn` already worked *across frames*.
The one axis that fails is **an exception raised in a frame below the one that
installed the handler**. Rows 16 and 19 are the load-bearing measurements — they
say *why*.

### Why it fails

mutsu records a resume point as `resume_ip: Option<(code_fingerprint, ip)>`
(`vm/vm_run_loop.rs`), and `take_resume_ip_for(code)` hands it back **only** when
the fingerprint matches the currently-running `CompiledCode`. A point recorded in a
callee frame is deliberately discarded, because resuming there would jump to an
arbitrary op index in the wrong frame's op array.

That guard is correct and cannot be relaxed: mutsu's VM recurses on the **Rust**
stack for every call (`call_compiled_function_fast` runs the callee's ops in its
own `while` loop, `exec_one` re-enters for nested regions). By the time the `Err`
reaches the region that owns the `CATCH`, every Rust frame between the `die` and
the handler has already been popped by `?`. The continuation the ticket asks for
does not exist any more — there is nothing left to resume *into*.

Rows 16 and 19 show what rakudo actually does, and it is not "save a continuation":
rakudo runs the handler **in the dynamic scope of the throw, before unwinding**.
The handler sees the dying sub's `$*WHERE`, and it runs *before* that sub's `LEAVE`
phaser. `.resume` is then not a jump at all — it is the handler simply returning,
and the `die` evaluating to `Any`.

mutsu already implements exactly that shape for CONTROL exceptions:
`try_resume_safe_control_inline` (`runtime/builtins_control_flow.rs`) runs a
resume-safe `CONTROL` block **inline at the `warn` raise site**, reconstructing the
installing frame's locals from `env` by name, and returns the value the suspended
`warn` evaluates to. That is why rows 01 and 14 pass. Nothing about that mechanism
is specific to `warn`.

## Decision

**A `CATCH` handler that can resume runs at the throw point, in the dynamic scope
of the `die`, before any unwinding.** `.resume` is the handler returning normally;
the throw expression yields `Any` and the dying frame continues with all its Rust
frames intact. A handler that runs inline and does *not* resume still has to
transfer control to the end of its own block, so the throw site returns the
exception **tagged** with the owning region's token and the handler's verdict; the
owning `TryCatch` applies that verdict without re-running the handler body.

This generalizes the proven CONTROL mechanism to `CATCH` rather than inventing a
second one.

### Gate: resume-*capability*, decided at compile time

Registration and inline execution happen only for a `CATCH` block that lexically
contains a `.resume` call, detected by scanning the emitted `catch_start ..
control_start` op range for a `CallMethod`/`CallMethodMut` named `resume`
(`OpCode::TryCatch::catch_resume_capable`). Every other `CATCH` keeps today's
unwinding path bit-for-bit.

The gate is deliberately *capability*, not the CONTROL path's much stricter
*safety* (`control_block_is_resume_safe`, which demands that the block
*unconditionally* resumes). The verdict tag above handles the "ran inline but did
not resume" branch, so the analysis does not have to prove anything — it only has
to be conservative in one direction, and "no `.resume` token in the range" is a
sound proof that the block cannot resume.

### Blocking markers, so no handler is ever skipped

A region that would *stop* an exception from reaching an outer `CATCH` — one with
its own `CATCH` block, or a genuine `try` — pushes a cheap marker entry even when
it is not resume-capable. The throw site only takes the inline path when
`catch_handlers.last()` is itself resume-capable. Without the markers, an inner
non-resuming `CATCH` would be silently skipped in favour of an outer resuming one
(measured row 13), which is a worse answer than not resuming at all.

## Alternatives considered

### A. A saved resume point per frame (what the ticket proposed)

Generalize `resume_ip` into a stack of `(frame, ip, locals)` triples, and on
`.resume` re-enter each saved frame in turn.

Rejected. The frames are Rust frames. Re-entering `bad-sub` at op 3 with its
locals restored is not enough: the *caller* of `bad-sub` is `call_compiled_function_fast`'s
`while` loop, which has already returned; its `saved_stack_depth`, its routine
frame, its `let` marks and its pragma state are gone. Reconstructing them means
giving the VM a flat, heap-allocated frame array and a trampolined dispatch loop —
i.e. a level-2 VM redesign of the kind ADR-0001 §7 explicitly rejects absent a
measured need. It would also be *strictly more* machinery for a *strictly worse*
answer, since it still gets rows 16 and 19 wrong: a saved-continuation resume runs
the handler after unwinding, so the handler cannot see the throw's dynamic scope
and cannot precede the dying frame's `LEAVE`.

### B. Run every `CATCH` inline, ungated

Architecturally the most correct (it fixes rows 16 and 19 for *all* handlers, not
just resuming ones), and it is what rakudo does.

Rejected **for now**, on blast radius, not on principle. `die` is one of the most
heavily exercised paths in the interpreter (`dies-ok`, `lives-ok`, `throws-like`,
every `Failure`, every internal error routed to a `CATCH`), and moving *when* the
handler body runs changes the observable environment for all of them at once. The
gated form gets the whole measured resume table with no effect on any handler that
cannot resume. Ungating is Slice 3 below, and the phaser-ordering rows are the
reason to eventually do it.

### C. Intercept at the bytecode loop instead of at the throw opcodes

Hook `run_range` right after `exec_one` returns `Err` — the deepest point at which
all Rust frames are intact — so *every* error (including internal ones like
division by zero) becomes resumable with one hook.

Rejected. The resumed opcode's stack effect is unknown: after resuming a failed
mid-expression op we would not know how many values it should have pushed. The
throw opcodes (`Die`, `CallFunc("die")`, `CallMethod("throw")`) each have a
statically known effect — push exactly zero or one value — which is what makes the
inline path safe there and unsafe in general.

## Consequences

- `.resume` works from arbitrary call depth, through loops, nested blocks and
  `try`, for `die`, `.throw` and user `Exception` subclasses.
- The handler for a resume-capable `CATCH` now runs in the dynamic scope of the
  throw, which is what rakudo does (row 16) and which also fixes the phaser
  ordering (row 19) for those handlers.
- A resume-capable `CATCH` block's own locals are reconstructed from `env` by name
  for the inline run, and mutated slots are flushed back — the same trade-off (and
  the same helper) the CONTROL path has carried since the cross-frame resumable
  `warn` work. A handler lexical that lives only in a slot and never reaches `env`
  is therefore not visible to an inline run.
- A throw raised while the installing region's *own* code object is executing is
  deliberately left on the pre-existing frame-local `resume_ip` path. That path
  already resumes it correctly, and the inline path would swap `self.locals` for
  an `env` reconstruction of the very same frame and then drop the handler's
  writes to the live slots on restore (`t/resume.t` and
  `t/topic-quoted-method-call.t` catch exactly this).
- Entering a resume-capable region clones its `CompiledCode` into an `Arc`, the
  same cost the `resume_safe` CONTROL path has always paid. It is per *region
  entry*, so a resume-capable `CATCH` inside a hot loop would pay it per
  iteration. Acceptable while the construct is rare; if a real workload shows up,
  the fix is to cache one `Arc` per code object rather than to ungate less.
- `.resume` reached from a *nested VM run* (`EVAL`, a `dies-ok { }` block, the
  `map`/`grep` eager loops) is not inline-resumable: `with_nested_registers`
  clears `catch_handlers` for the nested run, exactly as it already clears
  `resume_ip`. Those shapes keep today's behaviour.

## Implementation status

- **Slice 1 (implemented, 2026-09-07)** — the mechanism above:
  `OpCode::TryCatch::catch_resume_capable`, the `catch_handlers` stack, the
  `catch_inline_verdict` error tag, and the inline runner
  (`runtime/catch_inline.rs`) hooked at `OpCode::Die`, `builtin_die` and
  `Exception.throw`. Pinned by `t/exception-resume-cross-frame.t`, which covers
  every row of the table above, including the rows that already passed.
- **Slice 2 (implemented 2026-09-29, #9896)** — row 13: an exception an inner, non-resume-capable `CATCH`
  rethrew cannot be inline-resumed by an outer one, because the inner marker
  blocks the inline path (correctly — see "Blocking markers"). Doing this properly
  means running the *chain* of handlers inline, innermost first, which is
  Alternative B restricted to rethrow.
- **Slice 3 (implemented 2026-09-29, #9896)** — ungate: run every `CATCH` inline (Alternative B), which
  closes rows 16 and 19 for non-resuming handlers too. Trigger: a roast/battery
  failure that turns on handler-vs-`LEAVE` ordering, or on a `CATCH` observing the
  throw's dynamic scope.

## Amendment (2026-09-25): CONTROL handlers that can resume (#9469)

Before this amendment a CONTROL handler ran inline at a `warn` raise site only
when the compiler proved it `resume_safe` (`control_block_is_resume_safe`: it
always resumes). Every other CONTROL handler unwound, and could resume only
through `resume_ip`, which only the call-op arms record. So `.resume if $flag`
did nothing for a warning raised by an opcode (`"a" ~ Any`) or in a callee.

**Decision.** CONTROL uses the same gate as CATCH. A CONTROL block whose op range
contains a `.resume` call is resume-*capable*
(`OpCode::TryCatch::control_resume_capable`) and registers its bytecode in its
`ControlHandlerEntry`, next to a per-activation `token` drawn from the same
counter as `CatchHandlerEntry::token`. At the raise site
(`Interpreter::try_control_inline`, `runtime/control_inline.rs`) the active
handlers are tried innermost first, each with only the handlers outside it
registered:

- resumed: the raise site continues;
- declined (no `when`/`default` matched): try the next outer handler; if every
  handler declined, the default handler prints the warning and resumes;
- handled without resuming: the raise site returns the warn signal stamped
  `(token, Handled)`;
- reaching a handler that cannot run inline: fall back to unwinding. When
  handlers inside it already declined, the signal is stamped
  `(outermost declined token, Unhandled)`.

On the unwinding side, a region whose token is at least the stamp's token
applies the stamp instead of running its handler: the stamping region applies
the verdict, and regions nested inside it (larger tokens) decline. Nested active
regions always have increasing tokens, so one stamp covers the whole chain.

Unlike CATCH, a same-frame raise is also run inline. The `resume_safe` path has
always done that, and an op-raised warning has no `resume_ip` to fall back on.

**Still open (closed by the next amendment).** A CONTROL handler with no
`.resume` kept the unwinding path, so an op-raised warning in a callee under it
was lost at the call boundary (the resume value in `return_value` was read as a
`return`). Tracked as #9510.

## Amendment (2026-09-26): every CONTROL handler runs at the raise site (#9510)

**Decision.** The resume-capable gate is dropped for CONTROL:
`OpCode::TryCatch::control_resume_capable` is removed and every
`ControlHandlerEntry` carries its handler's bytecode, so `try_control_inline`
runs every active handler at the raise site, as rakudo does. The
"cannot run inline, unwind" fallback is gone with it; a handler that ends its
region without resuming still returns the `(token, Handled)` stamp.

Two consequences:

- **Cost.** Carrying the bytecode used to deep-clone the enclosing
  `CompiledCode` and `CompiledFns` on every region entry (#9172), the reason
  this was deferred. The copy is now taken once and shared:
  `CompiledCode::shared_snapshot` caches one `Arc` per code object (a chunk that
  grew after the copy is served a fresh clone), and
  `Interpreter::shared_fns_snapshot` caches one per `CompiledFns::id` (redrawn on
  every mutation, never reused). The resume-capable CATCH entries use the same
  two caches.
- **Same-frame writes.** An op-raised warning in the frame that installed the
  handler now runs it inline too. The handler works on an env reconstruction of
  that frame and flushes its writes to env; when it resumes, the op site's
  reconcile copies them into the live slots, but when it ends the region the
  stamp returns straight to the region with no call boundary in between. The
  region therefore reconciles its frame's slots when it applies a `Handled`
  stamp.

## Amendment (2026-09-29): every CATCH handler runs at the throw point, as a chain (#9896)

**Decision.** Slices 2 and 3 are done together. `OpCode::TryCatch::catch_resume_capable`
is removed: every region with an explicit `CATCH` registers its handler's
bytecode (through the same `shared_snapshot` caches as CONTROL), and only a
`try` with no `CATCH` stays a blocking marker. At a throw site
(`Interpreter::try_catch_inline`) the active handlers run innermost first, each
with only the regions outside it registered:

- resumed: the throw expression yields `Any` and the throwing frame continues;
- handled (a `when`/`default` matched): the exception is stamped
  `(token, Handled)` and unwinds to that region, which ends normally;
- declined, or re-threw an ordinary exception (`.rethrow`): the next outer
  handler sees it, still at the throw point — this is row 13;
- raised a control signal (`next`, `return`, ...): the signal is raised from
  the throw point, on top of the stack, as rakudo does — a `next` reaches the
  loop innermost at the `die`. A `return` is targeted at the routine that
  installed the handler, so the routines in between do not take it;
- reaching a marker: unwind, with the exception stamped by the outermost
  handler that already ran, so none runs twice.

A region applies a stamp carrying its own token and lets through one carrying a
smaller token (a region nested inside the stamping one, whose handler already
ran in the chain). The value a `when`/`default` succeeded with travels next to
the stamp (`CatchInlinePayload`) for `nqp::handle`'s `catch_value`.

**Same-frame throws are inline too.** A throw in the activation that installed
the region (same code object *and* same slot-stack base,
`CatchHandlerEntry::installing_base`) runs the handler on the live
`self.locals`; the frame-local `resume_ip` path is only reached behind a marker.
A recursive call of the same routine shares the code object but not the base,
so it gets the cross-frame treatment.

**The installing frame's view, not the throw site's.** Running every handler
inline made the old env reconstruction's blind spot common: a lexical the
handler reads by name was looked up at the throw site, where a same-named
lexical of the dying routine shadows it (`*%matcher` in `Test.rakumod`'s
`throws-like` around a `fails-like`). A cross-frame run now

- seeds the handler's slots from the installing activation's live slots, which
  sit intact below the throw site on the shared slot stack (ADR-0077), and
  writes changed slots straight back;
- runs with the installing activation's env — the `saved_env` of the call frame
  it pushed next — as the parent of the handler's overlay, with the throw
  site's dynamics copied in so the handler still sees them (row 16); writes to
  a name the throw site shadows go to that saved env only;
- takes that activation's saved upvalue array and switches `current_package`
  to the installing one, so a module-private helper the handler calls resolves.

Not every call path pushes a `call_frames` entry (the fast call path saves the
caller env itself and chains the callee's over it). Where none is found the
handler runs in the throw site's env, as Slice 1 did, which still resolves
through that chain.

**Rust-side catch points are markers too.** Rust code that runs user code and
handles its failure itself — the LEAVE queue guard that collects phaser
exceptions into `X::PhaserExceptions`, the `react` event loop that wraps a
`whenever`'s error in `X::React::Died`, the multi-dispatch message builder that
falls back when a user `.raku` dies — pushes a catch marker
(`push_catch_marker` / `with_catch_marker`). Forcing a lazy `gather` did so
too until #24895: its body runs in its own captured env, and no call frame
records the forcing frame's. The gather's collector now records it
(`GatherPuller`), so an outer handler runs at the throw and can resume the body.
Otherwise an outer handler would
run at the throw for an exception that never reaches it, and again for the one
that does. A new such site needs the same marker.

Rows 16 and 19 now hold for every handler, resuming or not.
