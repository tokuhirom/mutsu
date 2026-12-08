# ADR-20479: A routine that contains a closure still takes a light frame

- **Status**: Accepted (2026-12-08; maintainer decision given in the orchestrator session, recorded
  on [#20480](https://github.com/tokuhirom/mutsu/pull/20480))
- **Issue**: [#20479](https://github.com/tokuhirom/mutsu/issues/20479); campaign context
  [#9170](https://github.com/tokuhirom/mutsu/issues/9170),
  [#15737](https://github.com/tokuhirom/mutsu/issues/15737) /
  [ADR-15737](15737-raku-level-call-path-footprint.md),
  [#19680](https://github.com/tokuhirom/mutsu/issues/19680) (Math::Sequences)
- **Related**: [ADR-0018](0018-slot-addressed-lexical-capture-and-env-sync.md) (slot-addressed
  lexical capture), [ADR-0092](0092-closure-capture-is-a-chained-tier-not-a-merged-copy.md),
  [ADR-0094](0094-closure-capture-kept-set-is-not-narrowed.md) (the kept set is not narrowed),
  [ADR-0113](0113-frame-lexical-inner-subs.md) (a call-only `my sub` stops barring the light paths)

## Context

`CompiledFunction::has_inner_subs` (`detect_inner_subs`) is set for any body with a closure (a
non-empty `closure_compiled_codes`: a block, pointy block, `gather`, `.map({...})` argument) or a
`CallOnValue` / `CallOnCodeVar` op. It bars the routine from every light call path: positional-light,
light-named, TRIR and the JIT entry. Such a routine always takes the full call path. That path pushes
a call frame and a routine-stack entry, clones an env tier, binds through the general binder, and
mirrors parameters into the env.

Measured per call (release, callgrind, 100,000 calls, the 10-call program subtracted):

| body | Ir per call |
| --- | ---: |
| `sub f($n) { $n + 1 }` | ~129 |
| `sub g($n) { if $n < 0 { my &c = -> { $n }; c() }; $n + 1 }`, closure never created | ~20,800 |
| `sub g($n) { my &c = -> { 1 }; $n + 1 }`, created, captures nothing | ~22,100 |
| `sub g($n) { my &c = -> { $n }; $n + 1 }`, created, captures `$n` | ~23,500 |

So nearly all of the cost is the gate, not closure creation (~1.3-2.7k). It is paid on calls that never
create the closure too. In Math::Sequences' `strict-partitions(38)` (#19680) the routine is called ~3k
times at ~29k Ir each (the general binder alone is ~17.5k, `(Int:D $n, Int :$target = $n)`), in a run
whose own instructions are ~0.89G.

The gate exists for three reasons, each a thing a closure needs that a light frame does not set up:

1. **Name-based capture.** A closure captures the frame's variables through the env
   (`capture_closure_env`; the lexical half is slot-addressed per ADR-0018, the rest is the kept set of
   ADR-0094). A light frame keeps parameters in slots and mirrors into the env only the slots the
   compiler marked `needs_env_sync`.
2. **`return` from a nested closure** targets this routine and needs its routine-stack entry.
3. **Inner sub registration** (`RegisterDecl`) needs the registry snapshot/restore. ADR-0113 already
   moved call-only `my sub`s out of this reason; it stays a gate for the rest.

MoarVM has no such gate. A frame's layout is static, a closure (`takeclosure`) keeps a pointer to its
outer frame, and a frame a closure captured is promoted to the heap when it is captured. A call costs
the same whether or not the body contains a closure, and capture is O(1).

## Decision

**D1. Promote a light frame on demand.** A routine whose only gate reasons are 1 and 2 (closures,
`CallOnValue` / `CallOnCodeVar`; no `RegisterDecl`, `samewith`, `callframe`, capture or `once`, which
keep their own gates) takes the light path. The first op on that call that needs the full frame
*promotes* it: closure creation (`MakeLambda` family, `MakeGather`, `MakeBlockClosure`) and a call on a
code value. Promotion builds exactly what the full path's entry builds (the routine-stack entry, the
env tier holding the parameters, the call-frame ids) from the light frame's slots, then continues as
the full path would. A call that never reaches such an op never pays for it.

Promotion and full-path entry must be **one implementation**. The full path's entry setup is
factored into a `materialize_routine_frame` step that both the full call and the promotion call, so
the two cannot drift (the AGENTS.md "one implementation" rule, applied to frame setup).

**D2. Scope of the first slice.** Admit only bodies whose closures are created at statement level of
the routine (not inside a loop the JIT has entered), and keep TRIR and the JIT entry gated. The first
slice moves the routine call from the general binder to the light binder plus an on-demand
promotion, with no change to how a closure captures.

**D3. Free-variable-only capture is not part of this decision.** Capturing only the compiler's
free-variable list (no env) would make capture O(f). It is correct only if the free-variable
analysis is complete, and today it is not: `EVAL`, `::("$name")`, `OUTER::` / `CALLER::` and
interpolated names all read by name. ADR-0094 measured that narrowing the kept set buys nothing on
the creation side. Per AGENTS.md "Gain and risk", D1 is the mechanism that cannot go wrong under
incomplete analysis: a promoted frame offers a closure exactly the env the full path would have.
Free-variable capture stays the long-term direction of #9170 and needs its own ADR, after the
single-store work removes the env's authority.

## Expected gain

- Micro: a closure-bearing routine that does not create its closure goes from ~20.8k Ir toward the
  light floor (~0.2-2k). One that does create it saves the general-binder share (~10-17k) and pays the
  promotion (a few k, proportional to its parameters).
- `strict-partitions(38)`: every call creates its `gather`, so every call promotes. The saving is the
  binder difference, ~3k calls x ~10k Ir, about 30M of ~0.89G (~3-4%). **This does not reach #19680's
  1.5x goal alone.** The rest of that run is gather creation and pull, `.map` per `take` and
  env-by-name reads (see #19680's status comments).
- Ecosystem-wide, every small routine that holds a block it rarely runs (error paths, `with` /
  `orwith` arms that are closures, lazy defaults) moves to the light path.

## Consequences

- One more frame state ("light, promotable") the debugging tools and `callframe` must understand.
  `callframe` / `CALLER::` stay gated, so no observer sees an unpromoted frame.
- The light binder's coverage becomes the limit. Signatures it cannot bind (the general-binder-only
  shapes listed in `is_light_call_eligible`) keep the full path, unchanged.
- A promotion is an O(p) step (p = parameters), so it may not be placed inside a loop of the body.
  D2's statement-level rule ensures that for the first slice.

## Alternatives considered

- **Status quo.** It costs ~20k Ir per call on every closure-bearing routine.
- **Always build the env lazily per variable** (read-through from slots on a by-name miss). It is
  finer grained, but it changes every by-name read path and the env/slot invariant (ADR-0097 §15),
  for no gain over D1 on the workloads measured.
- **MoarVM's model: static frames, an outer-frame pointer, heap promotion on capture.** This is the
  end state, but it presupposes that slots are the only authority (single store). D1 is the step that
  is valid before that.
- **Free-variable-only capture (D3).** Rejected for now; see D3.

## Open questions

- Whether `CallOnValue` / `CallOnCodeVar` alone (no closure created here) needs promotion at all: a
  `return` inside a closure targets the routine that *created* it, which a light caller never is.
  If so, they can leave the gate without promotion.
- Whether the JIT entry can admit promotable frames once D1 has landed.
