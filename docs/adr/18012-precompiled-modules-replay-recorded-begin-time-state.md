# ADR-18012: A precompiled module replays its recorded BEGIN-time state instead of re-running BEGIN blocks and traits

- **Status**: Accepted (maintainer decision 2026-11-21; proposed 2026-11-21)
- **Issue**: [#18012](https://github.com/tokuhirom/mutsu/issues/18012) (uniname-words 8.5x,
  MagickWand 11x, Readline 7x rakudo on a warm load). It also serves
  [#18003](https://github.com/tokuhirom/mutsu/issues/18003).
- **Resolves**: the divergence that [ADR-0134](0134-begin-time-prologue.md) §3 accepts ("module
  BEGINs run on every load ... until precompiled bytecode exists"). It also resolves the
  "BEGIN-time state" item that [ADR-11756](11756-compiled-bytecode-precompilation.md) §2 defers to
  "a separate ADR".
- **Builds on**:
  - [ADR-11756](11756-compiled-bytecode-precompilation.md): the compiled-section cache, its key
    and its privacy rules.
  - [ADR-12026](12026-precomp-hit-loads-from-facts-and-decodes-lazily.md): a hit is served from
    load facts, and registration stays executed code.

## 1. Context

Rakudo precompiles a module once. The precompiled compunit carries its **serialized BEGIN-time
state**: the values that BEGIN blocks and `constant`s left in lexicals, and the routines and
types that traits mixed into. A warm load deserializes that state and runs no BEGIN code at all.

mutsu caches compiled code (ADR-11756, ADR-12026) but not BEGIN-time state, so every load re-runs
the module's BEGIN prologue and every trait application. The measured cost, release build, both
implementations warm:

| load | mutsu warm | rakudo warm | rakudo cold | where mutsu's time goes |
|---|---:|---:|---:|---|
| uniname-words `t/01-basic.rakutest` | 7.95 s | 0.93 s | 11.4 s | 90%: a `BEGIN` that builds a table over every code point |
| `use MagickWand` | 3.85 s | 0.34 s | 15.0 s | 82%: 670 `is native` traits, each a parametric-role mixin |
| `use Readline` | 2.5 s | 0.40 s | 8.1 s | 280 `is native(LIBREADLINE)` traits, each re-running a `dir(:test(rx))` |

mutsu's warm load is faster than rakudo's *cold* one on all three, so no single operation is
slow: the work is repeated on every load. Making the work faster cannot close a 7-11x gap. The
close condition of #18012 (within 3x of rakudo warm) is reachable only by not doing the work on
a warm load.

There is also a compatibility gap, not only a speed one. Rakudo evaluates a module's BEGIN-time
environment reads (`%*ENV`, `dir`, `$*KERNEL`) once, at precompilation, and freezes the result.
mutsu re-reads them on every load, so a module whose BEGIN reads the filesystem can behave
differently on mutsu and rakudo.

## 2. Decision

### 2.1 Record, then replay

The **first** load of a module (a precompilation miss) runs exactly as today. While it runs, the
loader records a **BEGIN effect log**: what the unit's BEGIN-time phase changed. That phase is the
ADR-0134 prologue, `constant` initializers, `use`-time imports and trait applications.

The log is stored in the module's ADR-11756 cache entry, next to the compiled section. A
**hit** replays the log in place of running the prologue and the traits. Replay is data
application, not code execution: it binds recorded values and attaches recorded mixins. It
calls no Raku code.

### 2.2 What the log records

Three record kinds, each added in its own slice (§4):

1. **Static lexical values.** These are the final value of each unit-level lexical that a BEGIN
   or a `constant` wrote, in the frame shape ADR-0134 §2.1 defines: a Scalar gets a fresh
   container holding the value, and an `@`/`%` lexical binds the same object. The value must be
   in the serializable set: `Int`, `Num`, `Rat`, `Str`, `Bool`, `Nil`, enums, type objects
   (recorded by qualified name), `Buf`/`Blob`, and `List`/`Array`/`Hash`/`Map`/`Pair` of those.
2. **Trait results on declarations.** A trait that mixes a role into a routine or attribute is
   recorded as *"declaration D does role R with arguments A"*. D is the declaration's stable site
   id, which ADR-11756 already hashes. A is a list of serializable values and references to other
   declarations by site id; for example, `NativeCall::Native[$r, $lib]` names `$r` by its own
   site id. Replay composes the same mixin the trait composed.
3. **Registry deltas** that a BEGIN or trait made outside the unit's own declarations: an
   `EXPORTHOW` declarator, a metamodel `add_method`, or a stash entry. Each is one typed record.
   ADR-12026 keeps the unit's own registration as executed code, and this ADR does not change
   that.

### 2.3 Anything else falls back to today's behaviour

If any BEGIN-time effect produces something the log cannot represent, the entry is marked
**replay-unsafe**. Examples: a closure stored in a lexical, an instance with arbitrary
attributes, an open handle, a value derived from a thread or Promise. A replay-unsafe entry
loads exactly as today, re-running the prologue and the traits. The fallback is the existing,
tested path, so an incomplete log can cost speed, never correctness. This is the "sound
mechanism" preference in AGENTS.md: replay happens only when the log is complete by
construction.

### 2.4 Invalidation

The log lives in the ADR-11756 entry and is invalidated with it: by the source hash, the
dependency entries' hashes and the mutsu build id. Like rakudo, a BEGIN that reads the
environment sees it **at precompilation**, and its result is frozen until the entry is
invalidated. This matches rakudo, and §1 counts it as a compatibility gain. A `no precompilation`
module never gets a log.

### 2.5 Trust boundary

The log is read from the cache directory that ADR-11756 already trusts for compiled sections,
under the same privacy and `O_NOFOLLOW` rules, so this adds no new trusted input. Replay
executes no Raku code and never `EVAL`s a recorded string. A malformed or truncated log is
rejected as a cache miss, never trusted partially. Decoding is bounded by the entry size and
raises no panic (docs/security.md: allocations sized by untrusted input need a bound).

## 3. Consequences

- **Expected gain.** uniname-words, MagickWand and Readline drop the 80-90% that is BEGIN and
  trait work on a warm load. That is the only route to #18012's close condition.
- **BEGIN-time side effects run once.** Output from a module BEGIN (`say` in a BEGIN) appears
  at precompilation only, as on rakudo. A test that relied on mutsu's per-load re-run is wrong
  by rakudo's standard and is updated.
- **Each record kind has two implementations: the trait or BEGIN that produces the effect, and
  the replay that re-applies it.** A parity test pins that they agree. Every slice runs each
  affected module's test suite cold (record) and warm (replay) and compares the outputs.
- **The cache entry grows** by the size of the log. uniname-words' table is the largest known
  case: one hash of names over the code-point range.

## 4. Implementation plan

| slice | records | first target |
|---|---|---|
| S1 | static lexical values (§2.2-1), the replay-unsafe marker, the cold/warm parity harness | uniname-words `t/01-basic` within 3x rakudo warm |
| S2 | trait mixins with arguments (§2.2-2) | `use MagickWand` and `use Readline` within 3x rakudo warm |
| S3 | registry deltas (§2.2-3) | modules whose BEGIN reaches the metamodel; target set from the ecosystem ledger |

## 5. Alternatives considered

- **Keep re-running the work and make each piece faster** (cheaper `dir`, cheaper mixin
  composition). Rejected as the plan, kept as slices: mutsu already beats rakudo's cold load,
  so the work is bounded by its volume, not its speed. The bounded slices #18012 names stay
  worth taking.
- **Snapshot the interpreter heap after the BEGIN phase.** Rejected: it serializes pointers,
  thread state and everything reachable, it cannot be bounded or validated, and it would make
  the cache a code-execution boundary.
- **Serialize values as `.raku` source and `EVAL` them on load.** Rejected: it runs code from
  the cache (a trust-boundary change), it is lossy for type objects and containers, and it is
  slower than direct decoding.

## 6. Open questions

- Whether a role argument that is itself a parametric type (`Native[$r, CArray[int32]]`) needs a
  type-expression record or can be named by its canonical name. S2 decides this from the
  MagickWand corpus.
- Whether S3 should instead extend ADR-12026's load facts. This is decided at S3, once S1-S2
  have shown how large the deltas are.

## Amendment 2026-11-22: S1 replays per `BEGIN` expression, checked against its inputs (Proposed)

- **Status**: Accepted (2026-11-22, by the maintainer). Conditions on the S1 implementation PR: it
  shows that no dispatch path can bypass the code watch (a ratchet or a structural guarantee, not a
  convention), and its body carries a warm-versus-cold output comparison (replay off and on) over a
  broad set of module-heavy distributions besides the standard parity set.

§2.3 marks a whole entry replay-unsafe when any effect cannot be logged. S1 records at a finer
grain: each value-position `BEGIN` of a module mainline (`BeginOnceExpr`) is its own record. A
body that cannot be proven replay-safe keeps running on every load. The other bodies of the
same mainline still replay. The prologue-lifted `BEGIN`s of ADR-0134 are outside S1 and keep
running, as today.

A body is recorded only when all four of these hold:

1. **Static scan.** Every opcode is on an allow-list. Methods and `nqp::` ops are admitted
   only by name, and only when their built-in form computes a value. The scan admits no
   declaration, no closure, no read of a global, package or dynamic variable, and no output.
2. **Code watch.** No other compiled code runs while the body runs. Every dispatch loop and
   the JIT entry build their polls with `DispatchPolls::enter(code)`, which is the only
   constructor. While a body is recorded, that constructor reports the code it is given.
   TRIR routine entry reports too.
3. **Faithful values.** The value and the changed unit lexicals decode back to exactly what
   they are. They share no container with each other or with any lexical that outlives the
   body.
4. **Inputs.** The log keeps the encoding of every unit lexical the body reads or writes, as it
   was before the body ran. A replay compares these first. If they differ, the body runs
   instead. This happens when an earlier `BEGIN` that is not replayed sets one of those
   lexicals differently on another load.

Conditions 1 and 2 leave the body no input other than its code, its constants and the lexicals
of condition 4. Its result is therefore a function of those, and the per-expression grain
stays complete by construction, as §2.3 requires.

One recording run cannot store a complete log: a mainline that reaches a `BEGIN` which already
ran during the module's own compile. That run stores no log at all. The next load runs the
mainline without compiling anything, so it records the whole log.

`MUTSU_BEGIN_REPLAY=0` turns S1 off.

## Amendment 2026-12-16: S2 defers a confined trait to its declaration's first use

- **Status**: Accepted (2026-12-16, by tokuhirom, as proposed). Replaces §2.2-2 (trait results as replayed records) and the
  S2 row of §4. S1 and its 2026-11-22 amendment are unchanged.

### Why §2.2-2 does not work as written

The 2026-12-14 step-0 measurement on #18012 found that one upstream NativeCall
`is native` application leaves three things on its routine `D` that §2.2-2's record
("D does R with arguments A") cannot hold:

1. `setup-nativecall` binds `D`'s `$!do` to a fresh closure (`-> |c { ... }`) that closes over
   `self`;
2. composing the role body runs `INIT my Lock $setup-lock .= new`, a new `Lock` per routine;
3. the composition registers a pun class per routine (`Native[$r,$lib]` keyed by `D`'s `WHICH`).

Recording them would need a closure-instantiation record, a fresh-object record and a
registry-delta record for a class. Each one widens what replay rebuilds from the cache: a
captured environment, an object identity, a class. Replaying through `compose_role_on_value`,
as §2.2-2 says, keeps paying the composition, which is 63% of one application. So the saving
is about 37% of the trait work.

### Measurements (2026-12-16, profiling build of main, warm, rakudo 2026.11 warm)

| load | mutsu | rakudo | ratio | trait share of mutsu's load (callgrind, inclusive) |
|---|---:|---:|---:|---|
| `use Readline` | 0.84 s | 0.46 s | 1.8x | already within the 3x close condition |
| `use MagickWand` | 1.46 s | 0.31 s | 4.7x | `try_imported_trait_mod` 72.5% of 5.21G Ir, 675 traits |
| Gnome::Gtk3 `t/ApplicationWindow.rakutest` (#18003) | 4.2 s | 0.82 s | 5.1x | `try_imported_trait_mod` 48.9% of 14.4G Ir, plus `eval_decl_trait_arg` 7.3%, 1,105 traits |

A module like these declares hundreds of native routines, and a program calls a few of them.

### Decision

A trait application whose effects the recording run proves **confined to its declaration** is
not run at registration on a warm load. It is recorded as *pending* on `D` and runs, exactly
as written, the first time anything uses `D`. A trait that is not proven confined runs at
registration, as today.

1. **What is recorded.** A `DeferredTrait { decl_site, trait_index }` per application:
   - `decl_site` is the ADR-11756 stable site id of `D`;
   - `trait_index` is the position of the trait among `D`'s traits.

   Nothing else is recorded. No value, closure, object or class comes from the cache. At the
   first use, the trait call is rebuilt from the compiled declaration, with the same handler
   lookup and the same `with_trait_dynamics` that registration uses today.
2. **The argument.** The trait's argument (`&library`, `&gtk-lib`) is still evaluated at
   registration and kept with the pending entry, so its side effects keep their order. A
   later slice may defer it too, when the recording run shows the expression is a read of a
   `constant`, a literal or a `&name`.
3. **Confinement proof.** The recording run is a cold load. It runs each trait under a
   `TraitWatch`, which is deny by default like S1's watch. An application is deferrable only
   when every effect falls in one of these classes:
   - a `does`/`but` on `D`, together with the pun class that composition registers under
     `D`'s identity;
   - attribute writes on `D` or its mixin;
   - wrap-chain edits of `D` (`$!do`);
   - objects created during the trait and reachable only from `D` (the role body's `Lock`);
   - reads of `D`, of the trait's own arguments and parameters, and of the dynamic
     variables `with_trait_dynamics` sets.

   Any other effect makes the application eager, for that application only. That includes
   a stash, `our` or dynamic write, output, a write to a lexical outside the trait's frames,
   `EVAL`/`require`, a thread or Promise, and a read of a dynamic variable registration does
   not set. So does a throw. The hook list is an enumeration, and an unhooked effect counts
   as "not confined".
4. **First use runs it.** The pending entry is reachable only through the accessors that
   hand out `D`. That is a structural guarantee: the field is private to one module, and a
   ratchet test fails on any other reader. The places to cover are:
   - the call path's read of `D`'s body (ADR-12026's lazy `compiled` handle);
   - `sub_value_from_function_def` and every `&name` binding (lexical, `our`, export
     tables, `unit_imported_callables`);
   - `.candidates` of a multi;
   - `trait_capture`'s write-back.

   Forcing runs the trait once, under a once-cell. The trait's own touches of `D` see the
   undecorated routine, as they do today. Another thread waits for the cell.
5. **Errors.** A trait that throws on its deferred run raises the same exception at that
   first use, not at load. The recording run already proved that it did not throw with that
   source and those dependencies. So this happens only when the trait reads something that
   changed between loads. Rakudo freezes the trait at precompilation, so it would not throw
   there either.
6. **Kill switch.** `MUTSU_BEGIN_REPLAY=0` turns deferral off, as it does S1.

### Soundness

A deferred trait runs the same code on the same `D` with the same arguments and dynamics. Its
effects are confined to `D`, so nothing can tell whether it ran at load or at first use:
anything that could tell has to use `D`, and using `D` runs it first. Trust is unchanged
(§2.5). The cache now holds only site ids and indices, which are checked against the compiled
declaration. A mismatch is a cache miss. Replay builds no object from cache bytes and
`EVAL`s nothing.

### Expected gain

The saving is the trait share above, minus the traits of the routines a program actually uses:

- `use MagickWand`: about 1.46 s to about 0.45 s, roughly 1.4x rakudo.
- The Gtk test: about 4.2 s to about 2.1 s, roughly 2.6x rakudo.

Both come under #18012's 3x close condition. The same applies to any module whose trait
decorates many routines: every NativeCall binding and any `is cached`-style wrapper trait
that passes the proof. Cold loads are unchanged. The per-application slices (#22235, #22250,
#22261) still help those.

### Costs and risks

- **A missed use site** would let a program see `D` undecorated. Mitigations: the private
  field plus the ratchet, a test per use site, and the cold/warm/kill-switch parity harness
  of the 12-12 plan run over MagickWand, Readline and Gnome::Gtk3.
- **The timing of a trait's work moves** to the first use. `--profile` and `--trace` show the
  trait under the first call, not under the `use`.
- **Memory.** A pending entry holds the argument value and the declaration's site id. That is
  about 1,100 entries for Gtk.

### Alternatives considered

| option | gain | verdict |
|---|---|---|
| Defer confined traits to first use (this amendment) | the trait share: 49-73% of these loads | proposed |
| §2.2-2 as written, replaying through `compose_role_on_value` | about 37% of the trait share | rejected: does not reach 3x |
| Record the closure, the `Lock` and the pun class, and replay without composing | close to the trait share, minus the decode | rejected: three new record kinds that rebuild a captured environment, an object identity and a class from cache bytes (§2.3's surface) |
| Keep shaving the per-application cost | 5-10% per slice so far | kept as independent `todo:perf` work; cannot reach 3x alone |

### Implementation plan (replaces the S2 row of §4)

| slice | content | gate |
|---|---|---|
| S2a | `TraitWatch` and the `DeferredTrait` record in the begin log; record only, no deferral yet | parity harness green, and the log lists MagickWand's 675 traits as deferrable |
| S2b | the private pending field, the forcing accessors and the ratchet; deferral on | parity harness plus one test per use site; MagickWand and Gtk warm timings in the PR |
| S2c | optional: defer the argument when it is a `constant`, a literal or a `&name` read | the Gtk `eval_decl_trait_arg` share |

## Amendment 2026-12-16 (2): the confinement proof is an allow-list of the shipped NativeCall `is native` candidate (Proposed)

- **Status**: Proposed (2026-12-16; the maintainer chose this route on #18012 the same day).
  Replaces item 3 ("Confinement proof", the `TraitWatch`) of the previous amendment and its
  S2a row. The rest of that amendment stays: the `DeferredTrait` record, how first use runs the
  trait, errors, the kill switch, soundness and the measurements.

### Why not the general `TraitWatch`

The S2a design pass on #18012 (2026-12-16) listed the write funnels a deny-by-default watch
would have to hook:
- the registry guards;
- cells, arrays, hashes, instances and `Env`;
- output, dynamics, threads, `EVAL` and `require`.

It also found that the trait we need to defer would fail such a watch even though nothing
outside `D` can see its writes:
- `check_routine_sanity` declares a nested `my sub`, which is re-registered through
  `routines_mut()` on every call;
- the dispatch and bareword memos write to interpreter caches.

Each such write would need its own argument that it is unobservable. That is several days of
classification, and the payoff is a single trait: every slow load measured in §"Measurements"
is upstream NativeCall's `is native`.

### Decision

A trait application is deferrable only when **all** of these hold:

1. The candidate that accepts it is the `multi trait_mod:<is>(Routine $r, :$native!)` of the
   NativeCall that mutsu ships (`modules/Rakudo-Core/lib/NativeCall.rakumod`).
2. That file's content hash equals the hash pinned in the source next to the allow-list.
   A test computes the hash of the file in the tree and fails when the two differ, so any
   edit to `NativeCall.rakumod` forces a new review of the candidate and an update of the
   pin in the same PR.
3. The application is not combined with another trait on `D` that runs code, such as
   `is symbol(...)` with a non-literal argument or a user trait. Literal-argument companions
   that NativeCall reads at setup time, such as `is symbol('x')` and `is mangled`, stay
   allowed, because the candidate reads them from `D` when it runs.
4. The recording run, which is the cold load, completed the application without an
   exception.

**The reviewed confinement argument for the pinned candidate** goes in a comment at the
allow-list:
- `check_routine_sanity($r)` only reads `$r`'s signature. It throws or returns; its nested
  `my sub` is frame-local.
- `$r does Native[$r, $lib]` composes onto `D`. The pun class it registers is keyed by `D`'s
  identity. The role body's `INIT my Lock` creates an object that only `D`'s mixin reaches.
- `$r.setup-nativecall` writes `D`'s `$!name`. It binds `D`'s `$!do` to a closure over
  `self` (= `D`) and renames that closure's code. It reads the module constant
  `$use-dispatcher` and the dynamic `$*W`, which is unset in mutsu.
- Every write that depends on the environment (`$mangler-for-lib`, the library lookup)
  happens in `!setup`, which runs at the first *call* in any case, not at trait time.

A trait that fails any of conditions 1–4 runs at registration, as today. User traits and
other modules' traits are not deferred; a later amendment can widen the list case by case,
each with its own pinned hash and review.

### Consequences

- **Smaller surface.** The interpreter needs no write hooks, and the hot paths pay nothing.
- **The allow-list must track the shipped NativeCall.** Re-vendoring or editing
  `NativeCall.rakumod` turns deferral off for every routine until the pin is updated. The
  test from condition 2 makes that visible in the same PR. Correctness is never at risk,
  only the speed-up.
- **Covered loads:** every NativeCall binding, including MagickWand, Gnome::*, Readline and
  the REA native modules. The expected gain in §"Expected gain" is unchanged.

### Implementation plan (replaces S2a and S2b)

| slice | content | gate |
|---|---|---|
| S2a | the allow-list with the pinned hash and its test; the `DeferredTrait` record written by the cold load; no deferral yet | the log lists MagickWand's 675 traits; the hash test fails on an edited copy |
| S2b | the private pending field, the forcing accessors and the ratchet; deferral on | the cold/warm/kill-switch parity harness over MagickWand, Readline and Gnome::Gtk3, plus one test per use site; warm timings in the PR |
