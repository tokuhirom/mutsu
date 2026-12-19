# ADR-22733: A monomorphic call site runs a small leaf method inline, with no call frame

- **Status**: Accepted (tokuhirom, 2026-12-19); Amendment 1 Accepted (tokuhirom, 2026-12-19): leaf-body execution moves to ADR-22739
- Date: 2026-12-19
- Issue: [#22733](https://github.com/tokuhirom/mutsu/issues/22733), for
  [#21074](https://github.com/tokuhirom/mutsu/issues/21074) (Anton's application benchmarks)
- Follows: [ADR-22636](22636-direct-method-frame.md) (the direct frame and its exhaustive op
  classification `frame_needs_v2`), [ADR-19288](19288-native-int-num-kernels.md) D4 (a fast
  path that bails before any effect and lets the ordinary path rerun).
- Revisits: [ADR-0006](0006-baseline-interpreter-optimizations.md) §3.2 (quickening rejected).
  This ADR does not rewrite shared bytecode; see §5.
- Related: [#18267](https://github.com/tokuhirom/mutsu/issues/18267) (the frame floor, ≤ 3k Ir
  per call), [ADR-22710](22710-phase-step-kernel.md) (construction kernels),
  [ADR-19537](19537-jit-specialized-method-calls-and-construction.md) stage S4 (leaf inlining in
  JIT code; see D7), [ADR-22739](22739-method-level-specializing-tier.md) (Proposed).

## Decision question

Rakudo removes most small method calls by inlining them; mutsu cuts the cost of each frame but
always builds one. Should a monomorphic method call site whose target is a small *leaf* body
(no calls, no loops, nothing that can observe a frame) run that body directly on the caller's
value stack, with no call frame, no `Env` and no routine record, and fall back to the ordinary
call whenever a guard fails or the body would do anything outside a closed op list?

## 1. Context

### 1.1 How much rakudo inlines on these workloads

MoarVM's profiler (rakudo 2026.11) counts, per routine, the entries that ran inlined into a
caller. Summed over all routines:

| script | routine entries | inlined | share |
| --- | ---: | ---: | ---: |
| Trie-creation-small | 14.3M | 9.3M | 65% |
| Grid-graph-shortest-path | 66.6M | 38.1M | 57% |

The inlined routines are accessors (`children`, `key`, `value`, `rank`: 90-100% inlined), small
core methods and the user's small methods. A call rakudo inlines costs it close to nothing.

### 1.2 What mutsu charges for the same shapes

Per call, callgrind slope over N = 2,000 vs 6,000, main `79bde40f`, profiling build. The class
lives in a module, and the loop runs in a method of another class (Trie's shape):

| call | mutsu Ir | Raku++ Ir |
| --- | ---: | ---: |
| `$o.value` (generated accessor) | 303 | 1,907 |
| `$o.getValue` (`method getValue { $!value }`) | 1,834 | 3,653 |
| `self.g($o)` with `method g(TT $x) { $x.value }` | 2,269 | 6,045 |
| `$o.setKey("a")`, `method setKey($k) { $!key = $k; self }` (`has str $.key`) | 11,375 | 8,704 |
| `$o.setValue(2e0)`, the same shape on `has num $.value` | 10,939 | 8,417 |
| `$o.setChildren(%c)`, `%!children = %ch; self` (typed hash attribute) | 33,183 | 15,300 |

Reads are already cheap: the accessor and read-only method tiers answer them without a frame.
Anything that **writes** an attribute takes the lean frame. `MUTSU_DIRECT_FRAME=why` shows why
the direct frame refuses the setters: the attribute write compiles to `SetLocal` of the
attribute's bound local (`LocalWrite`), plus `MarkArrayShareSource` and `CheckReadOnly` on the
parameter. Even admitted, the direct frame keeps a slot window, a slim record and a routine
frame: ADR-22636 targets ~3k per call, against ~0.3k for an accessor.

In Trie-creation-small, `setValue` runs 52,190 times, `setKey` and `setChildren` 50,981 times
each (mutsu's routine profiler). At ~11k Ir each, the two scalar setters alone are about 1.1G
Ir, roughly a tenth of the script. Fluent setters, `self`-returning chainers, small computed
getters (`method area { $!w * $!h }`) and delegators of this kind are common in module code.

### 1.3 Why a frame is needed at all, and when it is not

A frame exists so that something can see it or so that the body can use it: a backtrace,
`callframe`, `CALLER::`, a dynamic variable lookup through the caller chain, a phaser, a
`return` that must unwind, a closure capturing the frame, `callsame` and its kin, a lexical the
body declares, or a call the body makes (whose callee might do any of the above about its
caller). A body that does none of these, and cannot throw, is observably the same whether or not
a frame was pushed for it.

## 2. Decision

### D1. Inline-eligible bodies: a closed op list over the direct body

A method is inline-eligible when its *direct body* (ADR-22636 D3, with names resolved once and
replayed) consists only of the following ops, with forward jumps only:

- loads of parameters, of `self`, of constants and of replayed type objects;
- reads of the invocant's own attributes, and of an attribute of a parameter through an
  accessor the call-site tiers already answer without a frame;
- writes of the invocant's own scalar attributes (native or not), including the attribute's
  type check;
- arithmetic, comparison, string and boolean ops whose implementation is the shared primitive
  (ADR-0117 / ADR-0118), with the existing overflow and coercion behavior;
- `?? !!` and statement-level `if` joins (forward jumps);
- the method's return value: the last expression or `self`.

Everything else refuses the body: any call (sub, method, closure, operator overload
resolution that is not a core primitive), loops, `my` declarations, closures, phasers,
`return`/`fail`/exceptions raised explicitly, dynamic variables, `$_`/`$/`/`$!`, `callsame`
and kin, captures, slurpies, and every `Reflective` and `Dispatch` class of ADR-22636 D1. The
classification is a `match` over `OpCode` with no wildcard arm, so a new op refuses until it is
classified, as in ADR-22636 D1.

A size bound applies: at most 32 ops. Inlining is for small bodies; a larger body keeps its
frame.

### D2. Signatures

Admitted: positional parameters, plain or typed with a nominal type the site can check from the
value's tag (core types, a user class without `where`), with a default only if the default is a
constant. Refused: named parameters, slurpies, `is rw`/`is raw`/`is copy`, sub-signatures,
`where` clauses, coercion types, captures. (Named parameters are the subject of #22727 and #22600;
they can join later through the same plans.)

### D3. The site: monomorphic, guarded once per call

Inlining happens at a method call site whose inline cache (the site IC or plan of ADR-15737 D1 /
ADR-19537) is monomorphic. At plan install, when the resolved method is inline-eligible, the
plan records an *inline body*: the direct body with parameter and attribute operands rewritten
to stack positions and attribute slot indexes of the receiver's class layout.

Per call, the guards are the ones the plan already checks plus:

- the receiver's class is the class the plan was installed for (one identity compare; a mixin
  changes the class, so it fails the guard);
- the method-table epoch is unchanged (no `augment`, no `^add_method`, no new `wrap`);
- the profiler is not sampling and no debugger hook is armed (they attribute time and lines to
  frames).

A failed guard takes the ordinary path for that call.

**Invalidation.** Every event that can change what a call resolves to, or what the body does,
fails one of these guards on the next call:

| event | guard that fails |
| --- | --- |
| a method redefined, added or removed (`augment`, `^add_method`, a role composed later) | method-table epoch |
| `wrap` / `unwrap` of the method | method-table epoch (the wrap bump the plans already rely on) |
| a mixin (`$o does R`, `but`) on the receiver | class identity (the receiver's class changes) |
| a receiver of another class at the same site | class identity |
| the profiler starts sampling, or a debugger hook is armed | the per-call check of D3 |

**Give-up limit.** A site whose inline body bails or fails its class guard 8 times in a row
(the kernels' `MAX_BAIL_STREAK`) uninstalls the inline body from its plan and keeps the ordinary
call for the rest of the run. A successful inline run resets the streak. This keeps a
polymorphic or always-bailing site from paying the guard and the bail on every call.

### D4. Execution: effects last, bail before any effect

The inline body runs on the caller's value stack, inside the caller's run loop, through a small
dedicated executor over D1's op list. It pushes no call frame, record, routine entry or `Env`.

- **Every check precedes every effect.** The parameter type checks, the attribute type checks
  and every arithmetic op that can overflow or fail run first. The attribute writes run last,
  after which only loads and the return remain. Compilation of the inline body reorders nothing
  that is observable: D1 admits only ops without side effects besides the attribute writes, so
  moving the writes to the end is equivalent.
- **Bail.** If a check fails, or an op meets an operand it does not handle (a type the shared
  primitive would throw on, an overflow into a big integer the executor does not carry), the
  executor discards its temporaries, leaves the arguments on the stack as they were, and the
  call takes the ordinary path, which reruns from the start and raises the real exception with
  the real frame and backtrace (ADR-19288 D4). Because no effect has happened, the rerun sees
  exactly the state the inline body saw.
- **Result.** The return value is pushed where the ordinary call would have pushed it, through
  the plan's return fact (ADR-22636 D7). A declared return type is checked as part of the
  checks phase.

An inline body that is a candidate for a native kernel (a pure numeric getter) may later be
compiled by the existing Cranelift kernel compiler. That is an optimization of D4's executor,
not part of this decision.

### D5. Observability

Nothing can observe the missing frame:

- the body makes no call, so no callee can ask for its caller;
- it cannot throw: every error path bails and reruns with a frame;
- it reads no dynamic variable and declares nothing;
- `callframe` and `CALLER::` are refused by D1;
- the profiler and the debugger disable inlining (D3).

A debug build checks this: under `MUTSU_INLINE=check` (debug builds only) every inline call is
also run the ordinary way on a clone of the receiver, and the two results and the two receivers'
attributes must agree; a difference panics with the method and site. Stage 4 runs `t/` and the
roast whitelist in this mode once in CI.

### D7. Scope split with #18267 (ADR-22636, ADR-22710)

The three mechanisms cover different bodies and stack in this order at a planned site:

| body | mechanism | owner |
| --- | --- | --- |
| D1-eligible leaf (no call, no loop, ≤ 32 ops, checks-before-effects) | inline, no frame (this ADR) | the thread that implements this ADR |
| everything else a plan admits | direct frame (ADR-22636), then lean frame | #18267 |
| `new` / `BUILD` / `TWEAK` construction | phase-step kernels (ADR-22710) | #18267 |

- **#18267 keeps widening the direct frame**, including the setter refusals found for this ADR
  (`SetLocal` of an attribute's bound local, `MarkArrayShareSource`, `CheckReadOnly` on the
  parameter). Those fixes also benefit every setter-like body this ADR refuses (named
  parameters, a body with a call). This ADR does not change direct-frame admission.
- **This ADR adds only** the inline-eligibility classification (D1, D2), the inline body in the
  plan (D3) and the executor (D4). It reuses ADR-22636's direct body and `frame_needs_v2`
  classification as input and does not modify them; if it needs a new class there, it asks the
  #18267 owner.
- **Order of trial at a site**: the existing frameless tiers first (generated accessors and the
  kernels already answer reads at 0.3-1.9k), then the inline body, then the direct frame, then
  the lean frame.
  An inline-eligible method that bails falls through to whatever #18267 gives it.
- **Measurement**: a setter that #18267 moves onto the direct frame is the baseline this ADR's
  §3 targets are measured against at the time of each stage.
- **ADR-19537 stage S4** (leaf inlining in JIT code, Accepted, not started per the 2026-12-12
  plan on #19537) is the same idea for JIT-compiled callers. This ADR does it at the call plan,
  which every caller reaches, including the interpreter that runs the Anton bodies (§1.2). S4,
  if started, reuses D1's eligibility list as its admission instead of defining a second one,
  so that ADR-19537 D3's "one admission shared with method kernels" stays one list.
- **ADR-22739** (Proposed: type-specialized compiled bodies with deopt) would inline leaves in
  its own compiled code. Until it lands, this ADR is the inliner for every caller; after it,
  this tier still serves callers that ADR-22739 does not compile, and its retirement is
  decided by ADR-22739 §2 D8.

### D6. Switch

`MUTSU_INLINE=off` disables D3: every call takes the ordinary path, as before this ADR. It is
the rollback if an inline-related bug is found in a release. It is part of `compile_inputs::environment_fingerprint` only if
the inline body is ever stored in precompiled output; the intended design builds it at plan
install, at run time, so it is not.

## 3. Targets

Measured as §1.2 (callgrind slope, per call):

| call | today | target |
| --- | ---: | ---: |
| `$o.setKey("a")` | 11,375 | ≤ 1,500 |
| `$o.setValue(2e0)` | 10,939 | ≤ 1,500 |
| `$o.getValue` | 1,834 | ≤ 800 |
| `method area { $!w * $!h }` on a user class | (to measure) | ≤ 1,000 |

Workload: Trie-creation-small and Trie-creation (wall, PGO build, best of three), reported in
each slice's PR. Expected: about -10% on Trie-creation-small from the scalar setters alone.
`setChildren` (typed hash assignment) is outside D1 in this ADR: the hash copy can fail on an
element type mid-way, which breaks "every check precedes every effect". It is an open question.

## 4. Stages

1. The op classification (D1) and signature admission (D2), with `MUTSU_INLINE=why` printing the
   refusing op per method, like `MUTSU_DIRECT_FRAME=why`.
2. The inline body at plan install and the executor (D3, D4) for scalar attribute writes and
   reads, constants and `self`.
3. Arithmetic, comparisons and forward jumps in the executor.
4. The `MUTSU_INLINE=check` debug mode (D5), run over `t/` and the roast whitelist in CI once.

Each stage is its own PR with the §3 measurements.

## 5. Alternatives

- **Only cut the frame (#18267).** It helps every method, including the ones this ADR cannot
  inline, and continues regardless. But its floor is ~3k per call, against ~0.3-1.5k for a call
  with no frame, and rakudo's numbers come from removing the frame, not shrinking it.
- **Quickening (rewriting the caller's bytecode in place).** ADR-0006 §3.2 rejected it because
  `CompiledCode` is shared across threads and the JIT would see a different op stream. This ADR
  keeps the inline body in the per-site plan, which is already per site and already guarded, so
  neither objection applies. The bytecode is never modified.
- **Compile-time inlining.** A method call's target is not known at compile time (late binding,
  roles, mixins, `augment`), so it would need deoptimization. The run-time plan with a class
  guard gets the monomorphic case, which is the common one, with a plain fallback instead.
- **A general method JIT with inlining and deoptimization (MoarVM spesh-style).** It would cover
  bodies with calls and loops too. It is a much larger change (frame reconstruction on deopt for
  backtraces and `CALLER::`). This ADR is the frameless subset that needs no deopt; a general
  tier, if wanted, is a separate ADR.

## 6. Risks

- A missing D1 class that lets an observing op into an inline body. Mitigated by the exhaustive
  `match` (a new op refuses by default) and by D5's check mode.
- A guard missed in D3 (a way to change a class's method table without bumping the epoch). The
  same guard already protects the existing site plans, so a miss there is an existing bug either
  way.
- Footprint: a new executor adds code. It is deliberately small (D1's closed list) and replaces
  frame setup and teardown on the hot path, so the hot footprint should shrink; ADR-22730 D2's
  ratchet measures it.

## 7. Open questions

1. Whether `%!attr = %param` (typed hash or array attribute assignment) can be admitted: it
   needs the element type checks to run over the source before the target is touched.
2. Whether a body may call another inline-eligible method (nested inlining, depth ≤ 2). The
   callee would be inline too, so nothing could observe the missing frames; it widens D1 to
   accessors-of-accessors and delegators.
3. Whether private methods (`self!m`) can join: the call site is static, which makes D3 simpler.

## Amendment 1 (2026-12-19, Accepted): leaf-body execution belongs to ADR-22739

### What changed

ADR-22739 (the specializing tier, Accepted the same day) reached the same mechanism first. Its
stage S2, first slice (PR #22762), compiles a planned method body into a frameless executor. The
executor buffers stores to private scalar attributes and commits them after the body has run:
one store through `store_slot_checked`, several all-or-nothing through `store_slots_checked`. A
bail reruns the call on its frame. That is this ADR's D3/D4 for setters, with type feedback on
top. It is also built to grow to bodies with calls and `my`, which D1 refuses.

A prototype of this ADR's stage 2 was built the same way, as a method kernel with buffered
stores (`KMode::Setter`) at the plan's kernel slot. Its results were close to PR #22762's:

| `method setKey($k) { $!key = $k; self }` | Ir per call |
| --- | ---: |
| lean frame (before) | 11.4k |
| prototype of D3/D4, loop's call-site cost removed | about 2.0k |
| ADR-22739 S2 (PR #22762), loop removed | 3.3k |

Two executors for the same bodies would be two places to keep sound, so the prototype was not
merged.

### Decision

1. **Leaf-body execution is ADR-22739's.** D3 (the inline body in the plan) and D4 (the
   executor) are withdrawn. The stages of §4 are not carried out. ADR-22739's compiled bodies
   are the frameless path for leaf methods.
2. **D1 and D2 stay as the shared admission list.** A tier that runs a method body without a
   frame (ADR-22739's compiled bodies, ADR-19537 S4 if it starts) may use D1's closed op list and
   D2's signature rules. Every `OpCode` gets a class, with no wildcard arm, and no observing op
   is admitted. Whether to adopt the list is ADR-22739's decision; this amendment only keeps it
   available, so that there is one list rather than two.
3. **D5 (observability) and D6 (`MUTSU_INLINE=off`)** have no executor of their own any more.
   ADR-22739 has its own switch (`MUTSU_SPEC_TIER=off`) and its own deopt rules.
4. **§3's targets** (setters ≤ 1.5k Ir per call) cannot be met by removing the frame alone. A
   call to a generated accessor (`$o.key`, no frame at all) still costs about 1.6k Ir per loop
   iteration in the same harness. That cost is the interpreted call site: the call op,
   `try_jit_site_arm` / `direct_arm_value`, argument drops and the sink. Every method call pays
   it, inlined or not. It goes to #18267 (the frame floor), which owns the planned call site.
5. **D7** is reduced to: #18267 owns the direct and lean frames and the call site's fixed cost;
   ADR-22739 owns frameless execution of method bodies.

### Consequences

- No new executor; one place (ADR-22739) holds the soundness argument for frameless bodies.
- Trie's setters get their speedup from PR #22762 and its follow-up slices, not from this ADR.
- The open questions of §7 (typed hash attribute assignment, nested inlining, private methods)
  move to ADR-22739's slices if still wanted.
