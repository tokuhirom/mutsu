# ADR-11504: The last four `nqp::` ops — `forceouterctx`, the profiler pair and `p6staticouter`'s ownership

- **Status**: Accepted (2026-12-12, 1-A, 2-A, 3-B; maintainer decision: https://github.com/tokuhirom/mutsu/pull/21116#issuecomment-7644524005); §2.3 superseded by [ADR-21159](21159-p6staticouter-static-code-descriptor-chain.md) (2026-12-12)

## 1. Context

`docs/nqp-op-coverage.md` (measured 2026-12-07) counts 571 of 575 reachable ops implemented.
The four missing ones are what keeps #11504 and #11505 open:

| op | issue | category |
| --- | --- | --- |
| `forceouterctx` | #11504 | listed under "serialization context" |
| `mvmstartprofile`, `mvmendprofile` | #11504 | profiling |
| `p6staticouter` | #11505 | Rakudo p6*; decided in ADR-11505 §2.6 but blocked |

Everything else these issues listed is implemented (HLL config #11860, SC data ops #11884,
`nativecallinvoke` #20410, the p6* runtime ops and compiler forms) or recorded as not applicable
(`serialize`, `deserialize`). (The 2026-12-08 triage comment on #11505 says `p6store` and
`p6invokeflat` are unsupported. It probed them with no arguments; they are compiler forms that
match at arity 2, and the coverage script counts them.)

Each of the four needs a decision that is not mechanical. This ADR records the options for all
three decisions together, so both issues can close once the maintainer has chosen.

### 1.1 `forceouterctx($do, $ctx)`

What Rakudo 2026.11 does, measured:

```raku
use nqp;
sub mk($v) { my $x = $v; my &f = sub () { $x }; my $c := nqp::ctx(); [&f, $c] }
my $a := mk(1); my $b := mk(2);
my $f1 := nqp::decont($a[0]);
nqp::forceouterctx(nqp::getattr($f1, Code, q|$!do|), nqp::decont($b[1]));
say $f1();      # 2
```

- It rewrites the **code object in place**: every holder of `$f1` now reads the second frame's
  `$x`. It returns nothing useful.
- It does not check that the context belongs to the code's static outer. Given an unrelated
  context, the next call fails MoarVM's bytecode validation ("lexical operand index 11 out of
  range"), not an `X::` exception.
- Its only caller in the vendored tree is `modules/Rakudo-Core/lib/NativeCall/Dispatcher.rakumod`,
  which mutsu never loads: ADR-11203 runs NativeCall through the backend-neutral path. No
  ecosystem distribution in the repository calls it (`git grep forceouterctx`).

In mutsu a code object's outer is the `Env` captured in `SubData.env`, and `Value::Sub` holds an
immutable `Arc<SubData>`. The one per-routine *mutable, shared* state is ADR-11827's routine cell
(`src/value/routine_cell.rs`: lock-protected composition, signature, wrappers, rename).

### 1.2 `mvmstartprofile(%config)` / `mvmendprofile()`

`nqp::mvmstartprofile(nqp::hash('kind', 'instrumented'))` starts MoarVM's profiler for the rest
of the run (or until the end op), and `mvmendprofile()` returns the raw profile as a
`BOOTArray` of MoarVM's own call-graph/allocation records. Rakudo's `--profile` and
`Telemetry`-style tools are built on it. A `heap` kind writes a heap snapshot file instead.

mutsu has its own Raku-level profiler (ADR-0106: `--profile`, sampled time over the ip→line
table, exact counts at existing chokepoints). It is configured once per process:
`src/profile/options.rs` keeps the options in a `OnceLock`, and `vm_poll.rs` arms it exactly once.
No vendored module or ecosystem distribution in the repository calls either op.

### 1.3 `p6staticouter($do)`

ADR-11505 §2.6 decided the observable behaviour: the static (not running) code object of the
enclosing routine, `<unit>` at the top, chained through outer units; a running closure clone is
refused (`p6staticouter requires a CodeRef`, re-checked on 2026.11). It planned *a weak reference
from each compiled chunk to its enclosing chunk*. The 2026-10-21 review found the gap: a child
`CompiledCode` is owned (through `Arc`) by its parent's constant table and by any `SubData` made
from it, but nothing owns the parent on the child's behalf. A weak link breaks once the parent
chunk is dropped, while the child closure lives on.

When can a parent chunk be dropped while a child lives? A named routine's chunk is held by its
unit's routine table, and a unit's mainline by the unit, for the life of the process (main
program and loaded modules). The parent can die only when the whole enclosing chain is
transient: an `EVAL`'s unit, or a closure literal nested in another closure whose value was
dropped after it produced the escaping child.

## 2. Options and recommendations

### 2.1 `forceouterctx`

- **A. Mutate through the routine cell (recommended).** The routine cell gains an
  `outer_override: RwLock<Option<Env>>`, with an `AtomicBool` fast flag so routines that were
  never re-pointed pay one relaxed load at call entry. `forceouterctx` resolves `$ctx` to its
  frame's `Env` (`nqp_ctx` values already carry it; `nqp_ctx_of_env` in `nqp_ops_p6.rs`) and
  stores it. The call path reads the override instead of `SubData.env` when the flag is set.
  Unlike rakudo, a context whose frame is not the code's static outer raises a catchable
  `X::AdHoc` naming the op instead of corrupting the call: mutsu can check this cheaply (the
  context's code identity against the code's static outer, available once §2.3 lands), and a
  validation crash is not behaviour worth copying. That is a deliberate divergence, recorded in
  `docs/rakudo-divergences.md` in the implementing PR.
  - Pro: rakudo's in-place semantics for every holder, on the existing identity mechanism
    (ADR-11827), with no per-call cost for ordinary routines.
  - Con: one more read at routine entry for the flag. A new mutable outer also invalidates any
    static-link assumption ADR-12529/ADR-18393 make for that code object. The flag must make
    those paths fall back to the env-carried outer, exactly like a materialised env.
- **B. Answer a re-pointed clone.** Build a new `SubData` with the new env and return it.
  - Pro: no mutable state.
  - Con: the op's contract is in-place and it returns nothing; callers keep using the handle they
    passed. It would silently do nothing for them. Rejected.
- **C. Not applicable.** Record it under "Not applicable" in the coverage doc.
  - Pro: no work, and today nothing in mutsu calls it.
  - Con: it is a legal op in user code with clear semantics, and the reason "only NativeCall's
    dispatcher calls it" holds only while ADR-11203 stays as it is.

### 2.2 `mvmstartprofile` / `mvmendprofile`

- **A. Not applicable (recommended).** Record both under "Not applicable" in
  `docs/nqp-op-coverage.md`: the configuration keys and the returned records are MoarVM's
  profiler format (call-graph nodes keyed by MoarVM static frames and allocation REPRs), which
  mutsu has no equivalent of, and `--profile` (ADR-0106) is mutsu's profiler. No ecosystem code
  calls them; the coverage doc's existing reason for `serialize` is the same shape. The
  `t/vm/nqp-unimplemented-op-errors.t` probe that names `mvmendprofile` moves to another op
  mutsu does not provide (or checks the not-applicable message).
  - Pro: honest; no fake data that a tool would misread.
  - Con: a Raku tool that wraps a region with these ops gets an error on mutsu instead of a
    profile.
- **B. Run-time start/stop of ADR-0106's profiler.** The `OnceLock` becomes a switchable state;
  `mvmstartprofile` arms it with the config's kind (`instrumented` → ADR-0106's sampled+counted
  mode; `heap` → refused, or an explicitly named output path opened with `O_NOFOLLOW` per
  `docs/security.md`); `mvmendprofile` disarms and returns mutsu's own records, converted to
  nested `BOOTArray`/`BOOTHash` values.
  - Pro: region profiling from Raku code.
  - Con: an ADR-0106 amendment (its arming is once-per-process by design, and the sampler
    thread's lifetime changes); the returned structure would *look* like MoarVM's but mean
    something else, so any consumer written for rakudo misreads it.
- **C. Region start/stop only, no data.** Arm/disarm as in B, return an empty array, and let
  `--profile`'s report cover the region. Half of B's cost, still an ADR-0106 amendment, and the
  op's result is empty. Not recommended.

### 2.3 `p6staticouter`'s ownership (amends ADR-11505 §2.6)

- **A. A strong `Arc` from child chunk to parent chunk.** Always correct, but the parent's
  constant table already holds the child strongly, so this is an `Arc` cycle: every chunk of an
  `EVAL` unit or transient closure chain leaks for the process lifetime. Rejected.
- **B. Weak link, and the op answers null when the parent is gone (recommended).** Each
  `CompiledCode` gets `static_outer: Weak<CompiledCode>` (set by the compiler when it emits a
  nested chunk) and the precomp codec stores the parent's index within the unit, re-linked on
  load. `p6staticouter` upgrades the weak link; on success it answers a direct code object over
  the parent chunk (no captured env, a fresh object per call, as rakudo); if the parent chunk was
  dropped it answers `nqp::null`.
  - Pro: no cycle, no per-call cost, no change to ownership; exactly right for every chunk owned
    by a unit, which is every case the op is used on in practice (the MOP walking a routine's
    declaration chain).
  - Con: the chain can end early (null) for a closure that escaped a dropped `EVAL` or a
    dropped closure chain, where rakudo still answers. Recorded as a divergence with that repro.
- **C. Weak link plus an owner the closure keeps alive.** `SubData` (or the routine cell) holds a
  strong `Arc` to the **unit** its code came from, so a living closure keeps its whole unit, and
  every chunk in it, alive. Then B's weak link never breaks while the closure lives.
  - Pro: rakudo-exact.
  - Con: every closure value pays an extra `Arc` clone/drop (one atomic pair per closure
    creation, on a path ADR-18393 is shaving), and a long-lived closure pins its whole `EVAL`
    unit. Worth it only if B's divergence is ever seen in a real program.

## 3. Implementation plan

1. **Docs slice (if 2.2 A is chosen).** Move `mvmstartprofile`/`mvmendprofile` to "Not
   applicable" in `docs/nqp-op-coverage.md` with the reason above; re-run
   `scripts/nqp-op-coverage.py`; repoint the probe in `t/vm/nqp-unimplemented-op-errors.t:46`.
2. **`p6staticouter` (2.3 B).** `CompiledCode.static_outer: Weak` set at nested-chunk emission
   (`src/compiler/`), precomp codec field (parent index), the op in `nqp_ops_p6.rs` next to
   `p6getouterctx`. Test `t/vm/nqp-p6staticouter.t` (path per `scripts/migrate-t-layout.py
   --where`): `<unit>` at the top, the enclosing routine's name for a nested sub, the chain
   reaching `<unit>` and then null, a fresh object per call, a running clone refused, and the
   same answers from a precompiled module. Divergence entry for the dropped-`EVAL` case.
3. **`forceouterctx` (2.1 A), after 2.** Routine-cell field + fast flag, the call-entry read,
   the static-outer check, the slot-frame/static-link fallbacks keyed on the flag. Test: the
   repro in §1.1 (in-place, every holder), an unrelated context raising, a re-pointed routine
   still callable after `.clone` (the clone keeps the override, as rakudo copies the outer).
   Divergence entry for the raise.
4. Close #11504 and #11505 when the coverage table shows no missing op (575/575 or 573/573 with
   two not-applicable).

## 4. Consequences

- The nqp coverage campaign (#11488) reaches zero missing ops.
- One deliberate divergence per op for 2.1 A and 2.3 B, each with a repro in
  `docs/rakudo-divergences.md`.
- If 2.2 A is chosen, mutsu's profiler stays process-wide; a later need for region profiling is
  a new ADR amending ADR-0106, not this one.
