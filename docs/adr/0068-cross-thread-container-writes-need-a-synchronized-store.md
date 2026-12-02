# ADR-0068: A cross-thread aliased container write needs a synchronized store, not a name-keyed lane

- Status: **Accepted** (2026-09-06; §4 steps 1-3 implemented — see §13.4, with four routes added in §15; the read-side guard's cost measured in §14). Read side superseded by [ADR-8069](8069-shared-container-reads-without-a-contended-write.md) (2026-11-22); the write side stands, except its raw-pointer write through a cell's slot (§7), superseded by [ADR-18667](18667-a-store-through-a-cell-edits-a-held-reference.md) (2026-12-02).
- Date: 2026-09-05
- Relates to: [ADR-0001](0001-gc-strategy-and-phasing.md) §7 (layer 3c),
  [ADR-0013](0013-container-interior-mutability-cellvalue.md) §1.3-2 / §3 / §5 Q2,
  [ADR-0010](0010-cross-thread-lexical-sharing-scope.md),
  [ADR-0039](0039-container-lexicals-resolve-lexically.md) §8.6
- Supersedes nothing. Fires the revisit condition that ADR-0013 §5 Q2 set for itself.

## 1. Context

`crate::gc::gc_contents_mut` (`src/gc/gc_ptr.rs:786`) is the codebase's single
aliased-container-write primitive: given a `Gc<T>` whose strong count is greater than one it
hands out a `&mut T`, so a write through one alias is visible through every holder of the
node. That is how mutsu implements Raku container identity, and it is correct on one thread.
Its own `# Safety` clause names the gap:

> ... concurrent structural mutation from another thread remains routed through the
> synchronized shared-store lanes (the narrow cross-thread race deferred to ADR-0001 layer 3c).

There are **149 call sites** and none of them establishes that. The lanes
(`runtime/runtime_shared_vars.rs` — `assign_array_elem_to_shared_var`, `shared_array_elem_set`,
`push_to_existing_shared_var`, `__mutsu_atomic_arr::`) are keyed by **variable name** and seeded
from a spawning frame's env walk (`clone_for_thread_excluding`). A container that becomes
aliased by two VM threads any other way is written through `Vec::resize` / `HashMap::insert`
concurrently, which is a double free or a use-after-free.

ADR-0013 §5 Q2 resolved to defer this, with an explicit revisit condition:

> **Cross-thread race: defer to layer 3c.** ... Revisit only if gc-stress/S17 surfaces an actual race.

**That condition has now fired twice.** `news/2026-09/supply-act-serialization-and-the-concurrency-crash-cluster.md`
root-caused a months-old CI crash cluster (glibc corrupted-chunk abort in `__libc_free`,
SIGSEGV, both with `Failed: 0`) to exactly this hazard reached through a `Supply.act` tap's
captured `my @seen`; and the route audit in §3 below reproduces the same corruption through
routes that the `.act` fix cannot cover. ADR-0013 §1.3-2's premise — *"the `gc_contents_mut`
sites are overwhelmingly same-thread aliased writes, not live cross-thread races"* — is
measurably wrong for any program that shares one container across taps or `.then` callbacks.

### 1.1 A calibrated reproduction harness (this is the reusable part)

The previous investigation spent six sessions failing to reproduce, and its recorded next
steps (memcheck, then helgrind) were both dead ends. The harness that works is:

- the **real workload**, run many times as **separate processes**, under the `gc-stress` job's
  environment (`MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`), on a
  `--profile profiling` build;
- **CPU oversubscription is the necessary ingredient, not concurrency.** At 8-way on 12 cores
  the pre-fix `roast/integration/advent2014-day05.t` was 0/64 and 0/240 — clean. At **24-way on
  12 cores** the same binary and file failed 6/960 within seconds per batch. Every earlier
  "clean" measurement in this area was taken below the oversubscription threshold and means
  nothing.
- **mutsu's own `Vec` bounds check and glibc's allocator are the detectors.** Observed failure
  shapes in this session: `free(): double free detected in tcache 2`,
  `double free or corruption (out)` with a core dump, `double free or corruption (fasttop)`,
  SIGILL, and silent lost updates.

Negative results worth keeping (they narrow the next attempt):

- `valgrind --tool=memcheck` — 0 errors on a demonstrably racing workload (prior session). It
  serializes threads onto one core, which suppresses exactly the interleaving this class needs.
  **Do not start here.**
- `valgrind --tool=helgrind` — could not symbolize the optimized binary or unwind a frame; its
  1000 contexts were unusable (prior session).
- **AddressSanitizer** reports nothing, but its ~10x slowdown widens the window; it is a
  *scheduler*, not a detector, for this bug.
- **A hand-written minimal probe is not a substitute for the real file.** Five standalone
  probes written from the racing test's own source — same three writers, same
  `sleep rand`, same 20 emitters, at file scope and in a loop — were clean over 1440+ block
  executions at full power *with the fix disabled*, because they took the **synchronized lane**
  instead of the racing path (see §2). Shrinking the repro silently changed which store path ran.

### 1.2 The path oracle — how to tell exposure from coverage in one command

Rather than guessing, ask the binary which store path a workload takes. `rust-gdb`'s ignore
counter turns a breakpoint into a free call counter, with no rebuild:

```bash
MUTSU_FUDGE=1 rust-gdb -batch \
  -ex 'break src/vm/vm_var_assign_index_named.rs:2353' \
  -ex 'break mutsu::runtime::Interpreter::shared_array_elem_set' \
  -ex 'ignore 1 1000000' -ex 'ignore 2 1000000' \
  -ex 'run' -ex 'info breakpoints' \
  --args ./target/debug/mutsu <file>
```

Breakpoint 1 is the unsynchronized aliased element store (the site the crash backtrace named);
breakpoint 2 is the synchronized lane. `already hit N times` on 1 with nothing on 2 means the
workload is **exposed**. **STALE since §7 — read §13.1 before using this.** The guard §7 added
lexically contains that store site, so breakpoint 1 now fires on covered writes too; the
discriminator is the store site hit *without* the guard, which needs a third breakpoint. This oracle is deterministic, costs one debug run, and settled every
route in §3 in minutes — where the stress harness needs hundreds of runs to say the same thing
probabilistically.

## 2. The actual root cause is narrower and more specific than "149 unsynchronized sites"

The lane is not merely *incomplete*; it **hands the write to a mechanism it believes is
synchronized and is not.** `assign_array_elem_to_shared_var` bows out here
(`runtime/runtime_shared_vars.rs:181-186`):

```rust
// See `assign_hash_elem_to_shared_var`: an array already boxed into a
// shared `ContainerRef` cell is already shared through the Mutex; let
// the general assignment path write through it.
if matches!(self.env.get(key).map(|v| v.view()), Some(ValueView::ContainerRef(_))) {
    return None;
}
```

`ContainerCell` (`src/value/mod.rs:429`) is `{ value: Mutex<Value>, constraint: Mutex<...>, ... }`.
**That `Mutex` protects the cell's `Value`, not the container the `Value` points at.** The
element store clones the inner `Gc<ArrayData>` out from under the lock, releases it, and then
performs the aliased in-place mutation — `Gc::strong_count(items) > 1` ⇒
`gc_contents_mut(items)` ⇒ `autoviv_resize` ⇒ `Vec::resize`
(`vm/vm_var_assign_index_named.rs:2349-2357`) — with no lock held at all. The comment's
"already shared through the Mutex" is a **false premise in the code**, and it is the single
condition that fired on the confirmed-racing workload (verified with the §1.2 oracle: the
`return None` at line 185 fired 21/21 times).

A container reaches that state whenever the closure machinery boxes it into a shared cell —
most commonly because a **named sub closes over it** (ADR-0024's unit-lexical cells). In
`roast/integration/advent2014-day05.t` that is literally the first line of the file's first
block, `sub print($a) { @seen.push: $a }`, and it is why the racing shape could not be shrunk:
removing that sub moved the workload back onto the synchronized lane.

So the exposure surface is not "any of 149 sites" — it is **the set of ways a container becomes
cross-thread reachable while the name lane declines**, and the lane declines for five known
reasons: the name is not a plain lexical `@`/`%` (attributes, twigils); the name is masked as
re-declared; **the env entry is a `ContainerRef` cell** (this ADR's finding); the container was
never in a spawning frame's env; or the write is not name-keyed at all (`$obj.attr[$i]`,
`%h<k>[$i]`, a container returned from a method).

## 3. Route audit (measured this session)

Every route was probed in the day05 idiom — three writers (`=`, `~=`, `//=`) into one
container, 20 concurrent producers with `sleep rand` — and classified with the §1.2 oracle,
then confirmed with the §1.1 stress harness at 24-way on 12 cores.

| # | Route | Oracle: unsynchronized / lane | Stress result | Verdict |
|---|---|---|---|---|
| 0 | `Supply.act` tap captures (**fixed** by #7336) | — | 0 / 240 after the fix; 6 / 960 with the fix disabled, incl. `double free or corruption (fasttop)` + SIGILL | **Closed** — and this is the harness calibration |
| 1 | **plain `.tap` callback captures** | 20 / 0 | **4 / 960**, incl. `free(): double free detected in tcache 2` and `double free or corruption (out)` with core dumps | **RACES.** Not fixable by locking dispatch — `.tap` has no serialization guarantee in Raku |
| 2 | **`Promise.then` combinator callback captures** | 21 / 0 | **3 / 240**, lost updates | **RACES** |
| 3 | Object attribute (`has @.seen is rw`) written from two threads | 0 / 0 — reaches **neither** probed aliased-store site, nor `gc_data_mut`, nor the computed-attr sites | 1 clean run | **Unresolved** — the write takes some other path; needs its own trace before it can be called covered or exposed |
| 4 | `Thread.start` bodies (spawn via block-less `clone_for_thread`) | 21 / 0 | run incomplete at wind-down | **Exposed** on the oracle; same site as routes 1/2 |
| 5 | `Channel.Supply` tap captures | 20 / 0 | fails on a *single* run | **Exposed** on the oracle, but the single-run failure is a separate, deterministic Channel-supply delivery bug (values dropped/misordered), which must be fixed first before this route's race is measurable — **superseded by §11**: the delivery bug does not reproduce, the single-run failure was the competing-consumer divergence of [#7604](https://github.com/tokuhirom/mutsu/issues/7604), and the re-run oracle says 0 unsynchronized / covered |

Route 1 is the important one: it is the same shape as the fixed `.act` route, it races at the
same rate (0.42% vs 0.63% per run — statistically indistinguishable), it produces genuine
allocator corruption, and **the `.act` remedy cannot be applied to it**, because Raku
deliberately gives `.tap` no serialization guarantee. Serializing `.tap` dispatch would be a
private-dialect divergence, not a fix.

Routes 1, 2 and 4 all corrupt through the **same** site (`vm_var_assign_index_named.rs:2353`),
which is what makes a store-side remedy tractable: they are three doors into one room.

### 3.1 The unexplained `S17-procasync/stress.t` SIGSEGV

CI run 30590633128 (2026-07-30) killed the interpreter in the rakudo#3299 block (1200
`Proc::Async` instances inside a `react`). It has never reproduced (~130 targeted runs across
four configurations, plus this session's). It has no `Supply.act`, and `react`/`whenever`
already had a serialize group, so the `.act` fix does not obviously cover it. **This audit does
not explain it.** What it does supply is a reason the earlier hunts failed — every one of them
ran below the oversubscription threshold §1.1 identifies — and a cheap next step: run that file
under the §1.1 harness at 24-way, and run the §1.2 oracle over it to see whether its containers
are on the lane at all. Left recorded, not chased. **ANSWERED in §12 (2026-09-08):**
both were run; the file has no containers on either lane and stresses 0 / 48 at 24-way, so
it is not this class and it leaves this ADR.

## 4. Decision

**Adopt remedy (B) — synchronize the store at the container, gated by (C) — and reject (A).**
Concretely, in this order:

1. **(C) A process-global "more than one VM mutator thread is live" flag** (`AtomicBool`,
   `Relaxed` load), set on the first spawn and never cleared. Every synchronization added below
   is a no-op behind it, so a single-threaded program pays one relaxed load per aliased write.
   This is a prerequisite, not an optimization: it is what makes (B) affordable.
2. **(B) Repair the false premise in §2 first, as the smallest provable slice.** A container
   reached through a `ContainerRef` cell must have its structural mutation performed **while
   holding that cell's own lock**, or the lane must stop deferring to it. This is one lock,
   already owned by the aliasing edge, taken at a site that the code already documents as
   synchronized. Acceptance: routes 1, 2 and 4 go to 0 failures under the §1.1 harness at
   24-way, and their §1.2 oracle shows the write no longer racing.
3. **Then widen from there** to the remaining four lane-decline reasons in §2, each with its own
   oracle-classified probe and stress acceptance, rather than as one 149-site sweep.

### Why not (A), "synchronize the primitive"

`gc_contents_mut` returns a `&mut T` that **outlives the call**, so a guard cannot live inside
it; the lock would have to be taken by each of the 149 callers around its own mutation region.
That is not merely a large mechanical diff — it carries a deadlock-analysis obligation at every
site that can call user code while holding the lock. Quantifying that obligation, over the 149
sites:

| Bucket | Files | Character |
|---|---|---|
| VM store/assign paths | `vm/vm_var_assign_index_named.rs` (13), `vm_var_assign_ops.rs` (8), `vm_exec_dispatch.rs` (8), `vm_var_assign_post_incdec.rs` (4), `vm_var_assign_computed_attr.rs` (4), `vm_var_assign_coerce.rs` (3), `vm_var_index_tracking.rs` (2), `vm_var_elem_mutate.rs` (2) | **Can call user code while holding it** — `Proxy` STORE, `where` constraints, `AT-POS`/`ASSIGN-POS` overloads, tied accessors |
| Method dispatch | `runtime/methods_mut_dispatch.rs` (5), `vm_call_method_mut_ops.rs` (3), `vm_hyper_method_ops.rs` (4), `vm_call_method_ops.rs` (1), `runtime/methods_call_dispatch.rs` (2), `methods_classhow_dispatch.rs` (2) | **Can call user code** — the mutation region *is* a dispatch |
| Collection builtins | `runtime/builtins_collection_deepmap.rs` (4), `builtins_multidim_assign.rs` (2), `builtins.rs` (1), `utils/shaped.rs` (2) | `deepmap`/`deepmap`-alikes take a **user callback** |
| Value-layer mechanics | `value/value_methods_a.rs` (8), `value_methods_b.rs` (14), `entry_path.rs` (7), `native_backing.rs` (4), `aliased_mut.rs` (4), `native_cache_shapes.rs` (2), `view.rs`, `value_gc.rs`, `value_buf.rs`, `sync_cell.rs`, `mod.rs` | Mostly leaf; the safe part of the diff |
| NativeCall / NQP | `runtime/nativecall.rs` (2), `cstruct_layout.rs` (2), `nqp_ops.rs` (1), `methods_mixin_what_cache.rs` (1) | Can re-enter through an **outbound callback** (ADR-0063) |

**Roughly 45 of the 149 sites sit in buckets that can re-enter user code**, and mutsu's
identity-write pattern is deliberately re-entrant and aliased (`@a[$i] = @a[$j]`, a `Proxy`
whose STORE touches the same container). A non-reentrant lock there deadlocks; a reentrant one
does not actually exclude the second writer. This is the same objection ADR-0013 §3 raised
against option 2a (per-container `RwLock`) and it has not weakened. (A) is rejected on the
record.

### Why (B) and not "widen the lanes"

The finding's remedy 2 — register any container that *becomes cross-thread reachable* — is the
attractive framing, but "becomes cross-thread reachable" is a **whole-heap reachability
question mutsu has no answer to today**: it would need either a write barrier on every store of
a container into anything a worker can see, or a mark phase over each spawn's transitive
capture set. ADR-0039 §8.6 already documents why the cheap approximation fails — a routine the
block merely *calls* can reach a container no analysis over the block's own free variables can
see, which is why lane entries are published for everything and then retired as *transient*
rather than withheld. Widening that to full reachability is a GC-scale change, and it lands in
the territory ADR-0001 keeps rejecting.

(B) sidesteps the question: it does not ask *which* containers are shared, it makes the *write*
safe wherever the aliasing edge already carries a lock. §2 shows the first and largest such edge
already exists and is merely unused.

### What is explicitly NOT proposed

Level 2 — a full VM redesign for a MoarVM-style precise moving/tracing GC — remains rejected per
ADR-0001 §4.1 / CLAUDE.md. Nothing measured here is a *refcount ceiling*; it is a missing
mutual-exclusion edge. This ADR does not argue that case and must not be read as opening it.

## 5. Consequences

- ADR-0013 §5 Q2's deferral is **spent**: gc-stress/S17-class workloads have surfaced an actual
  race, with allocator corruption, on routes the `.act` fix cannot reach. The `# Safety` clause
  on `gc_contents_mut` and the header of `value/aliased_mut.rs` should stop describing the
  cross-thread race as "already lane-governed" and instead point at §2 and §3 of this ADR.
- The comment at `runtime_shared_vars.rs:181-186` ("already shared through the Mutex") is
  **wrong as written** and should be corrected even before a fix lands, because it is the reason
  the hole was invisible.
- The §1.1 harness and the §1.2 oracle become the standing acceptance gate for this class. A
  future "we could not reproduce it" is only meaningful if it was measured at oversubscription
  *and* the oracle confirms the workload is on the racing path.

## 6. Open questions

1. **Is the `ContainerCell` lock the right lock to hold across a structural mutation?** It is a
   `Mutex<Value>` whose guard is currently taken only to read/replace the `Value`. Holding it
   across the mutation excludes other writers through *the same cell*, but not a holder that
   obtained the `Gc<ArrayData>` by another route. Slice (B)-2's acceptance must therefore be the
   stress harness, not the argument.
2. **Route 3 (object attributes) is unclassified.** The probe reached none of the aliased-store
   sites this session probed. Trace it before assuming either coverage or exposure.
3. ~~**Route 5 is blocked by a separate Channel-supply delivery bug** (values dropped/misordered
   on a single, unloaded run). Fix that first; until then this route's race rate is unmeasurable.~~
   **ANSWERED (2026-09-08, §11).** The delivery bug does not reproduce; the single-run failure was
   rakudo's competing-consumer semantics for a channel-backed Supply, which mutsu broadcasts
   instead ([#7604](https://github.com/tokuhirom/mutsu/issues/7604)) — a compatibility bug, not a
   delivery one. With the idiom corrected the route reaches the cell-keyed guard (capture shape)
   or the name-keyed lane (named-sub shape) and the unsynchronized store not at all: 0 / 240 at
   24-way.
4. ~~**Does the (C) flag belong in `gc_contents_mut` itself** (one relaxed load at the primitive,
   for every site at once) or at each synchronized store? Measuring the primitive-level load
   against the bench CI is the deciding datum, and it was not taken this session.~~
   **ANSWERED (2026-09-09, §14).** It stays at the guard. The gate as placed is free — a program
   that never spawns a mutator thread measures −0.5% (noise) over 6.4M reads that would each
   have locked — so moving the load down to the primitive's 149 sites would buy nothing it does
   not already have.

## 7. Implementation (2026-09-06): what was measured, and which premises above were wrong

Status moves to **Accepted**. Steps 1 and 2 of §4 are implemented
(`src/value/container_lock.rs`, `Value::with_deref`/`into_deref`, the element
store in `vm/vm_var_assign_index_named.rs`). Step 3 — widening to the remaining
lane-decline reasons — is still open. Three things this ADR asserted did not
survive contact with the code, and they matter more than the fix itself.

### 7.1 The reproduction is far cheaper than §1.1 says

§1.1 requires a `--profile profiling` build, the `gc-stress` environment, and
**24-way oversubscription on 12 cores**, and reports 6/960 as a good rate. None
of that is necessary. On an ordinary `cargo build` debug binary, this six-line
program corrupts the heap on **93 of 96 runs**:

```raku
{
    my @a;
    sub put-it($i) { @a[$i] = 1 }
    await (^20).map: -> $t { start { for ^50 -> $k { put-it($t * 50 + $k) } } };
    say @a.grep(*.defined).elems;   # want 1000
}
```

It fails **20/20 with `MUTSU_GC=off`**, so the GC is not involved; it fails at
8-way, so oversubscription is not the ingredient either. Observed shapes:
`with_array_mut probed an Array` (`value/view.rs:849`), `Gc::drop strong-count
underflow`, `Arc counter overflow`, `corrupted size vs. prev_size`,
`double free or corruption`, `malloc(): unaligned tcache chunk detected`, and
silent short counts (906, 916, 180).

What actually decides whether a probe reproduces is **which store path it takes**,
exactly as §1.1's own negative result hinted — and the discriminator is not size
but *how the thread reaches the container*. A `start` block that mentions `@a`
lexically is excluded from celling by `thread_escaping_captures`
(`CompiledCode::compute_free_vars`) and lands on the synchronized lane, which is
why five hand-shrunk probes came back clean. Reaching the container through a
**named sub the thread body merely calls** defeats that analysis (ADR-0039 §8.6),
leaves the container celled, and puts the write on the racing path. That single
change turns a workload that needs hundreds of oversubscribed profiling runs into
one that fails on the first try.

Use the §1.2 path oracle to confirm a probe is on the racing path; then a plain
`for i in $(seq 96)` loop is a sufficient harness. Keep §1.1 for workloads (like
the real `roast/integration/advent2014-day05.t`) that cannot be reshaped.

### 7.2 "Hold the cell's lock across the mutation" is right; "the cell's Mutex protects the Value but not the container" is not the operative fact

§2 says the store "clones the inner `Gc<ArrayData>` out from under the lock,
releases it, and then performs the aliased in-place mutation". True — but the
consequence drawn from it (that the missing exclusion is between two *writers* of
one container node) is wrong twice over:

- **Two threads writing one celled container do not share a container node.**
  Instrumenting the store's node address across a run of the probe above shows
  **13 distinct `Gc<ArrayData>`/`Gc<HashData>` addresses**, because
  `Gc::make_mut` copies a node whose strong count is greater than one. A
  store-side lock keyed on the container node therefore excludes nothing: it
  left the failure rate unchanged. What every alias *does* share is the
  `Gc<ContainerCell>`. **The exclusion has to be keyed on the cell.**
- **The dominant race is writer-versus-reader, not writer-versus-writer.**
  `Value::with_deref` / `Value::into_deref` — the read chokepoint for every
  celled container — take the cell's `Mutex<Value>` and clone the inner `Value`
  out. The store takes that same `Mutex` only long enough for
  `descend_container_ref` to derive a raw pointer into the slot, then drops it
  and mutates for the rest of the statement. So reader and writer never excluded
  each other **at all**, and a reader that clones a `Value` mid-overwrite takes a
  refcount on a node the writer has already dropped. Cell-keyed exclusion on the
  write side alone took 95/96 failures to 13/96; adding the *same* exclusion on
  the read side took it to **0/240 at 24-way, and 0/96 at 8-way**.

The accurate one-line root cause is therefore: **the element store does not hold
the cell's lock at all, so it excludes neither another writer nor a reader.**

### 7.3 Route acceptance (debug build, `MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`)

| Route (§3) | Before | After |
|---|---|---|
| 1 — plain `.tap` callback captures (the day05 `@seen[$_]` idiom) | 17 / 96 | **0 / 96** |
| 4 — `Thread.start` bodies | 64 / 64 | **0 / 64** |
| celled array element store via a named sub | 93 / 96 | **0 / 240** (24-way) |
| celled hash key store via a named sub | 95 / 96 | **0 / 240** (24-way) |

Route 3 (object attributes) remains **unclassified**, route 5 remains blocked
behind the Channel-supply delivery bug, and §3.1's `S17-procasync/stress.t`
SIGSEGV remains unexplained. Those are step 3.

### 7.4 The mechanism that was adopted

`value::container_lock` — a table of 64 striped `Mutex<()>`, keyed by the
address of the shared `ContainerCell` (falling back to the container node for an
uncelled root). Not the cell's own `Mutex<Value>`: `descend_container_ref` must
take that lock to derive the pointer it returns, so a guard object holding it
across the mutation region would self-deadlock on every nested read of the same
cell. A separate lock sidesteps that, and answers §6 question 1 —
`ContainerCell`'s `Mutex` is *not* the right lock to hold, but its *identity* is
exactly the right key.

Two properties keep it deadlock-free and affordable, and both are load-bearing:

- **A thread holds at most one of these locks at a time**; a nested acquisition
  is a no-op. No lock-ordering cycle can exist between two threads, and a store
  that re-enters another store cannot self-deadlock. This deliberately leaves a
  hole (a nested read of a *different* cell is unprotected) — §6 question 1's
  answer, that acceptance must be the stress harness rather than the argument,
  applies to it.
- **§4 step 1's gate is what makes it free.** A program that never spawns a VM
  mutator thread pays one `Relaxed` load per read/store and never touches a
  mutex. §6 question 4 is answered by placement rather than measurement: the gate
  sits in `ContainerStructGuard`, not in `gc_contents_mut`, so the primitive's
  147 other call sites are untouched.

## 8. Step 3, first slice (2026-09-06): route 3 is classified, and it was the worst one

§3 left route 3 (an object attribute written from two threads) **Unresolved** —
"the probe reached none of the aliased-store sites this session probed, nor
`gc_data_mut`, nor the computed-attr sites". Re-probed with the §1.1 harness now
that the harness is cheap (§7.1):

| route | before | after |
|---|---|---|
| `$obj.attr[$i] = v` from 20 threads | **96 / 96** | **0 / 240** (24-way) |
| `$obj.attr{$k} = v` from 20 threads | 0 / 96 | 0 / 240 (24-way) |
| `$obj.attr.push($v)` from 20 threads | **95 / 96** | **0 / 240** (24-way) |

So route 3 is not merely exposed: at 96/96 it is the highest rate any route in
this ADR has shown, with `corrupted size vs. prev_size`,
`double free or corruption (top)` and a NaN-box tag panic, and with the
name-keyed lane never consulted — which is exactly right, because an
attribute-rooted store is not name-keyed at all. §3's "Unresolved" was a probe
that missed, not an absence.

The reason the earlier probe found nothing is worth recording: it looked for the
*aliased-store* sites, and this route does not use them. `$obj.attr[$i] = v`
lowers to `__mutsu_index_assign_method_lvalue`, whose whole body writes through
the container the accessor just handed back — so the exclusion goes on **that
container**, once, and covers every write in the function regardless of which
internal helper performs it. That is the same "find the funnel, not the sites"
shape §2 used for the celled route.

### A mutating METHOD is a third funnel

`$obj.attr.push($v)` raced at 95/96 and goes through neither store funnel. Four
breakpoint probes (`call_method_mut_with_values`, `try_native_array_mut`,
`proxy_subclass_array_mutate`, `gc_data_mut`'s aliased branch) all came back
cold; the §1.2 oracle then showed it arriving as an ordinary *value* dispatch —
`exec_call_method_op` → `call_method_with_values`, once each. That is its funnel,
and excluding a small allowlist of mutator method names there
(`push`/`append`/`prepend`/`unshift`/`pop`/`shift`/`splice` plus the
`STORE`/`ASSIGN-*`/`DELETE-*` protocol names) takes it to **0/240 at 24-way**.

So step 3's shape is now clear, and it is not the "149-site sweep" §4 warned
against: there are **three funnels**, not 149 sites — the named element store
(§2), the attribute-rooted element store (above), and the mutating method. Each
was found the same way, by asking the §1.2 oracle which path the failing
workload actually took rather than by reading the write sites.

### Still open in step 3

- The other lane-decline reasons from §2 (twigil'd names, a container never in a
  spawning frame's env) are unprobed. Given the three funnels above, the
  expectation is that they arrive at one of them; probe before assuming.
- Route 5 is still blocked behind the Channel-supply delivery bug, and §3.1's
  `S17-procasync/stress.t` SIGSEGV is still unexplained.

Pinned by `t/concurrent-attribute-element-store.t` (4 rows, green under raku).

## 9. The mitigation the unsynchronized store had earned is retired (2026-09-07)

With the three funnels guarded, the celled path is synchronized, which falsifies
the premise of the one mitigation that had been put in place *because* it was
not. `CompiledCode::compute_free_vars` subtracted `thread_escaping_captures`
from `needs_cell_unvouched_containers` — every name a thread-escaping nested
closure captured was excluded from the declaration-site container cell and kept
the name-keyed lane, its comment saying that boxing one "turns
`start { @a[$i] = ... }` into a data race".

Removing the subtraction closes the last ADR-0055 name-hijack hole (a
`start`-captured `@a` resolving to a same-named lexical in whatever frame calls
the closure) and removes the last consumer of `CompiledCode::thread_escaping`,
which is deleted with its compiler plumbing. The four concurrency pins and all
five stress probes stay at 0 failures at 24-way across 240 processes.

The `todo/deep/` ticket predicted this would need "retire the lane for
containers that have a cell", not a deletion, because the lane also performs
dirty-marking and `sync_shared_vars_to_env` writeback. Measured, it does not:
the cell *is* the sharing, so a worker's `@b.push(30)` is visible in the
declaring frame with no writeback step. See
`news/2026-09/thread-escaping-container-cell-exclusion-retired.md`; pinned by
`t/thread-escaping-container-capture-is-lexical.t`.

## 10. Step 3, second slice (2026-09-08): the accessor-returned container, and why it was never a lock

`todo/deep/gc-contents-mut-cross-thread-aliased-writes.md` left one route open
and flagged it as needing "a decision, not a patch": a container handed back by
a **user-written** accessor.

```raku
class Holder { has @.items; method bag() { @!items } }
```

`$h.bag[$i] = 1` from 20 threads landed **418 / 543 / 304 of 1000** writes
(rakudo: 1000) — silent loss, no crash. The earlier attempt keyed that funnel's
guard on the shared invocant and still measured 24/24 wrong, and concluded that
the exclusion would have to cover the accessor dispatch. Both halves of that
conclusion turned out to be right, but only after a **deterministic bug** was
removed from underneath them.

### 10.1 The accessor assignment was rebinding the attribute, not storing through it

`method items { @!items }` hands back the attribute's own `Array`; in raku it
*is* that object, so `$obj.items = LIST` and `$obj.items[$i] = v` store **into**
that container. mutsu instead rebuilt the whole attribute map around a fresh
node (`assign_method_lvalue_with_values`'s `rw_attr_target` branch →
`Value::write_back_sharing`). That is observable with one thread:

```raku
my @alias := $h.bag;  $h.bag = (1,2,3);
say @alias;    # raku: [1 2 3]    mutsu: []
```

The generated accessor for the same attribute never had the bug, which is
exactly why `has @.seen` measured 0/240 in §8 while `method seen { @!seen }` lost
half its writes.

The concurrency consequence is the interesting one, and it is why no amount of
locking had moved the number: **the container's address moved on every write**,
so a guard keyed on it locked a different stripe each time (measured: four
distinct `Gc<ArrayData>` addresses in six writes from two threads). On top of
that, `write_back_sharing` commits a *copy of the whole attribute map* into the
shared cell, so a slow thread could clobber concurrent writes to unrelated
attributes as well.

`ArrayData::adopt_state_from` / `HashData::adopt_state_from` do the store in
place, preserving the node (and hence `.WHICH`) and dropping the map commit.
Pin: `t/attribute-accessor-container-identity.t`.

### 10.2 The guard is keyed on the invocant's attribute cell, and taken before the accessor runs

§8 put the attribute funnel's guard on the container the accessor handed back,
and deliberately left the accessor dispatch outside the region. With §10.1's
node churn removed the container is stable again — but it is still the wrong
key, because the *read* that races is the accessor's own read of the live
container's elements, and that read happens before any guard exists.

The `Gc<InstanceAttrs>` of the invocant is the right key: measured, it is
identical on every write from every thread reaching the same object, and no
store moves it. `builtin_index_assign_method_lvalue` now acquires the guard on
it **before** the accessor dispatch, so the whole read-modify-write — accessor
call, element modify, store-back — is one critical section. A non-instance
invocant keeps the previous container/cell key.

This is the decision the ticket asked for. Its cost is that user code (the
accessor body) now runs inside the region. The at-most-one-lock rule makes that
safe against the obvious re-entrancy — an accessor that itself stores into a
container takes no second lock, so it cannot self-deadlock — and what remains
uncovered is an accessor that *blocks on another thread* while this one holds
the stripe. No such accessor exists in the suite, and the alternative is leaving
a live container's element read racing with a `Vec` reallocation, which is a
use-after-free.

### 10.3 Acceptance (debug build, `MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`, 24-way)

| Route | Before | After |
|---|---|---|
| `$h.bag[$i] = 1`, user accessor, array | 304-543 of 1000 writes landed | **0 / 96 failures** |
| `$h.bag{$k} = 1`, user accessor, hash | — | **0 / 96** |
| `$h.bag.push($v)`, user accessor | — | **0 / 96** |
| `$obj.attr[$i] = v` written INLINE in the thread body (no routine in between) | lost updates on 4 of 5 runs | **0 / 96** |
| §8's named-sub attribute store (regression check) | 0 / 240 | **0 / 96** |

The inline row is a route §8 never probed: with no routine closing over the
invocant the container never becomes celled, so neither the celled guard nor the
name-keyed lane applied to it. It is covered by the same change.
Pins: three new rows in `t/concurrent-attribute-element-store.t`.

### 10.4 Still open

*(Superseded in part by §11, which unblocks and classifies route 5.)*

Route 5 (`Channel.Supply` tap captures) is still blocked behind the
Channel-supply delivery bug, and §3.1's `S17-procasync/stress.t` SIGSEGV is
still unexplained. The remaining §2 lane-decline reasons (twigil'd names, a
container never in a spawning frame's env) stay unprobed; the expectation
recorded in §8 — that a new route arrives at one of the known funnels — held for
this one.

## 11. Step 3, third slice (2026-09-08): route 5 is unblocked, and it is covered

Route 5 (`Channel.Supply` tap captures) was the last route §3 left **Exposed**
on the oracle. §6 question 3 blocked it behind "a separate, deterministic
Channel-supply delivery bug (values dropped/misordered on a single, unloaded
run)", which had to be fixed before the route's race rate could be measured.
Both halves of that are now settled, and neither needed a lock.

### 11.1 The blocker was mostly a measurement artifact

The delivery bug does not reproduce. A `Channel.Supply` tap delivers every sent
value, in order, on a single unloaded run: 1000/1000 elements through a named
sub, and 100/100 values through the day05 three-writer idiom, both matching
`raku` on the same program.

What the original probe hit is a **semantic** divergence, not a delivery one.
Two taps on one `Channel`'s Supply are *competing consumers* in rakudo — each
sent value goes to exactly one of them (`a=1,3,5 b=2,4,6`) — while mutsu
broadcasts to all of them (`a=1,2,3,4,5,6` twice). The three-tap-writer FizzBuzz
idiom §3 used therefore cannot fill the array under rakudo at all, and reading
its mutsu output as "values dropped/misordered" was reading the divergence from
the other side. A `Supplier` is a genuine broadcaster and mutsu agrees with
rakudo there, so the fault is specific to the channel-backed Supply. Filed as
[#7604](https://github.com/tokuhirom/mutsu/issues/7604); it is a compatibility
bug, not a concurrency one, and it does not gate this route.

### 11.2 The oracle now answers "covered", in both shapes

With the idiom corrected to one tap (the shape that means the same thing in both
implementations), the §1.2 oracle says:

| Probe | `ContainerStructGuard::acquire_for` | `shared_array_elem_set` | unsynchronized aliased store |
|---|---|---|---|
| tap body writes captured `%seen` / `@log` / `$sum` directly | **100** | 0 | **0** |
| tap body calls a named sub that writes `@a[$i]` | 0 | **1000** | **0** |

So the capture shape is on the cell-keyed guard that §7 added, and the
named-sub shape is on the name-keyed lane — the same two outcomes routes 1 and 4
reached after step 1/2. The unsynchronized site is not reached at all. That is
what §8 predicted: a new route arrives at one of the known funnels rather than
needing a fourth.

### 11.3 Acceptance (debug build, `MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`, 24-way)

| Probe | Result |
|---|---|
| day05 three-writer idiom over one `Channel.Supply` tap, 20 emitters | **0 / 96 failures** |
| FizzBuzz three-writer idiom in one tap callback, 20 emitters | **0 / 96** |
| named-sub element store driven from a `Channel.Supply` tap, 1000 writes | **0 / 48** |

Pins: two new rows in `t/concurrent-celled-container-store.t`, which passes in
full under real rakudo as well as under mutsu.

### 11.4 Still open

*(Narrowed by §12, which removes `S17-procasync/stress.t` from this ledger.)*

Of §3's routes, none is now Exposed-and-unmeasured. What remains of step 3 is
§3.1's `S17-procasync/stress.t` SIGSEGV, still unexplained and never
reproduced, and the §2 lane-decline reasons that no route has yet exercised
(twigil'd names, a name masked as re-declared, a container never in a spawning
frame's env). Probe before assuming any of them needs a fourth funnel.

## 12. §3.1's `S17-procasync/stress.t` SIGSEGV is not this class (2026-09-08)

§3.1 recorded the 2026-07-30 CI SIGSEGV (run 30590633128, the rakudo#3299
block) as unexplained, and named the cheap next step: run the file under the
§1.1 harness at 24-way, and run the §1.2 oracle over it to see whether its
containers are on the lane at all. Both were done. The answer is that **the file
has no containers on either lane**, so this ADR's class cannot be its cause.

### 12.1 The oracle: essentially no aliased container mutation at all

Instrumenting has one wrinkle worth writing down. Most of this file's blocks run
their program in a **child** process through `is_run` / `doesn't-hang`, and a
breakpoint on the parent sees nothing of them — which is very likely why earlier
hunts learned nothing from instrumenting the file. So each block was extracted
and run directly.

| probe | `ContainerStructGuard` | `shared_array_elem_set` | unsynchronized aliased store | `gc_contents_mut<ArrayData>` |
|---|---|---|---|---|
| rakudo#3299 block (1200 → 100 `Proc::Async` in a `react`) | 0 | 0 | 0 | **1** |
| block 1 (400 `Proc::Async`, `.tap` writing a captured `$output`, `@got.push`) | 0 | 0 | 0 | **1** |

The single `gc_contents_mut` call in each is not a thread doing anything: its
backtrace is `exec_set_local_op` → `stamp_descriptor_name` for the `my @target`
/ `my @got` declaration, on the main thread, before any `Proc::Async` exists.

Block 1 is worth calling out because it *looks* exactly like route 1 — a `.tap`
callback closing over `$output`, with `@got` pushed from the main loop. It is
not: `$output` is a `Str`, not a container, and the `@got` push is unaliased, so
it never reaches the primitive. A route's shape is not evidence that it is on
the lane; the oracle is.

### 12.2 The §1.1 harness at 24-way

Debug build, `MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`,
24-way on 12 cores — the oversubscription that §1.1 identifies as the necessary
ingredient, and that every earlier hunt ran below:

| workload | result |
|---|---|
| the whole `roast/S17-procasync/stress.t` through `prove` | **0 / 48** |
| the rakudo#3299 block as a standalone program | **0 / 48** |

### 12.3 Consequence

§3.1 is answered and leaves this ADR. The crash remains a real, unexplained
one-off, but it is not a cross-thread aliased container write, and keeping it on
this campaign's ledger only makes the ledger wrong. It is tracked on its own
from here, as [#7609](https://github.com/tokuhirom/mutsu/issues/7609), which
also records the candidates this measurement does *not* exclude (the
`react`/`whenever` bookkeeping, `signal()` handler churn, `Proc::Async`
reaping state).

With §11 and this section, **nothing in §3 is Exposed-and-unmeasured any more.**
What was left of §4 step 3 at that point — the §2 lane-decline reasons that no
route had yet exercised — is measured in **§13**: a twigil'd name, a name masked
as re-declared, and a container that was never in a spawning frame's env are all
covered. §12.1 is the reminder to run the oracle rather than to reason from a
route's shape, and §13.1 corrects the oracle recipe itself.

## 13. Step 3, final slice (2026-09-08): the three unexercised §2 reasons, and a correction to §1.2

§2 lists five reasons the name-keyed lane declines a container element store.
Three had never been exercised by a probe: the name is not a plain lexical
`@`/`%` (a twigil), the name is masked as re-declared, and the container was
never in a spawning frame's env. Each now has its own oracle-classified probe
and stress acceptance, and **all three are covered** — by one funnel or the
other, with nothing reaching an unguarded store.

### 13.1 Read this before using §1.2's recipe again — it is stale

§1.2 says to break on "the unsynchronized aliased element store" and reads
`already hit N times` there, with nothing on the lane, as **exposed**. That was
true when it was written. It is **not true now**, and following it verbatim
produces a false positive: §7 put `ContainerStructGuard::acquire_for` at
`vm_var_assign_index_named.rs:2379`, and that guard is a scope guard whose
region lexically contains both the hash store and the array store further down
the same function. So the store site fires on covered writes too.

The discriminator today is **the store site hit *without* the guard**. Break on
three things, not two — `ContainerStructGuard::acquire_for`, the lane
(`shared_array_elem_set`), and the store site — and read:

| guard | lane | store site | verdict |
|---|---|---|---|
| N | 0 | N | covered by the cell-keyed guard |
| 0 | N | 0 | covered by the name-keyed lane |
| 0 | 0 | N | **exposed** |
| 0 | 0 | 0 | the workload does no aliased container write at all (see §12) |

### 13.2 The probes and what they measured

Breakpoint 3 below is `assign_array_elem_to_shared_var`, the lane's *entry*: it
counts declines as well as acceptances, so it confirms the probe really did put
the intended §2 reason in front of the lane rather than missing it.

| probe (§2 reason) | guard | lane entry | lane accept | array store | hash store | verdict |
|---|---|---|---|---|---|---|
| dynamic `@*log` via a named sub (not a plain lexical name) | 1000 | 1000 | 0 | 1000 | — | covered, cell |
| dynamic `%*reg` via a named sub (the hash twin) | 1000 | — | — | — | 1000 | covered, cell |
| `@seen` masked by a slurpy `*@seen` parameter (re-declared) | 0 | 1000 | **1000** | 0 | — | covered, lane |
| `@a` reaching the writer only as a parameter (never in a spawning frame's env) | 1000 | 1000 | 0 | 1000 | — | covered, cell |

The re-declared row is the interesting one: `thread_redeclared_vars` is keyed by
**name, not by scope**, so a slurpy parameter anywhere in the program masks the
outer container's writes too — and that decline lands them on the atomic
`__mutsu_atomic_arr::` store rather than off the edge.

### 13.3 Acceptance (debug build, `MUTSU_GC=on MUTSU_GC_EVERY_CANDIDATE=1024 MUTSU_GC_VERIFY=1`, 24-way)

**0 / 96 failures on each of the four probes** — 0 / 384 in total.

Pin: `t/concurrent-lane-decline-routes.t`. Note what it pins: rakudo gives
concurrent `@a[$i] = ...` no atomicity at all and loses updates on three of the
four blocks (1 of 4 passing, on each of three runs), so this is **mutsu's
exclusion invariant**, not a Raku guarantee — which is precisely what this ADR
set out to buy.

### 13.4 Step 3 is complete

All five §2 reasons are now classified, every §3 route is measured, and §12 took
the one unexplained crash off this ledger. The evidence across §8, §10, §11 and
§13 is consistent: this class has **three funnels** — the named element store,
the attribute-rooted element store, and the mutating method — and every route
tried since arrives at one of them. §8's advice stands for anything new: probe
first, with the corrected §13.1 recipe, rather than reasoning from a route's
shape.

What remains is not exposure but a **measurement**, and it is a perf question
rather than a correctness one: §7's read-side guard sits in `Value::with_deref`
/ `into_deref`, which are hot, and a threaded program now takes a mutex on every
celled-container read. Tracked separately as
[#7613](https://github.com/tokuhirom/mutsu/issues/7613) and **taken in §14** —
no threaded regression; on a shared cell the guard is a net win.

## 14. The read-side guard, measured (2026-09-09): no threaded regression

§13.4's remaining item — the perf cost of the read-side guard on a threaded
program — is now measured ([#7613](https://github.com/tokuhirom/mutsu/issues/7613)).
Full write-up in `news/2026-09/adr-0068-read-side-container-guard-measured.md`;
the operative results:

- **§4 step 1's gate is free, measured and not merely by placement.** A program
  that never spawns a VM mutator thread is within noise (−0.5%) over 6.4M reads
  that would each have locked. This is the datum §6 question 4 asked for, taken
  at the guard rather than at `gc_contents_mut`.
- **The cost is +5–7%, and it lands on a shape the ticket did not predict** —
  not the threaded program but the one that spawns a worker early and then does
  heavy *single-threaded* work through a bound container, paying the
  uncontended lock for the rest of its life because the gate is sticky. That is
  the ceiling, on a loop that does nothing but celled reads.
- **On genuinely concurrent programs the guard is a net win**: −12% with four
  workers on one shared cell, −13% oversubscribed 12-on-4 (−9% with JIT off).
  Serializing readers on a stripe is cheaper than four cores contending on the
  cell's own `Mutex<Value>` and on the inner node's refcount atomics. The guard
  removes a contention storm it was not designed to remove.
- **Striping granularity is not a lever.** Four independent cells measure
  −0.6% / +3.2%, so 64 stripes leave no false sharing worth chasing; and where
  the cost concentrates (one hot cell) more stripes cannot help, since the
  exclusion on that cell is what correctness requires.

No change was made. Two process notes for anyone measuring in this area again:

- **§1.1's "a minimal probe is not a substitute" applies to benchmarks too.**
  The obvious workloads — four `start` blocks over a captured `my @shared`, a
  captured scalar, a captured scalar holding an array, an attribute-rooted
  `$b.items[...]` — take *zero* guards, because a plain `@`/`%` lexical named by
  a `start` block is served by the name-keyed lanes and never becomes a
  `ContainerRef`. Benchmarking those yields a null result that means nothing.
  A `:=`-bound container is what reaches the read-side guard.
- **§13.1's corrected oracle is also the benchmark-validation tool.** Breaking
  on `container_lock::stripe_for` counts the mutexes a workload actually takes
  (it sits past both gates in `acquire`), so "does this benchmark exercise the
  thing" is one debug run and no rebuild.

`benchmarks/bench-threads.raku` was added so the bench CI carries a concurrency
series in `bench-history.tsv` from here on; there was none before.

## 15. Step 3, fourth slice (2026-10-09): four routes §13.4 called complete were not (#11701)

§13.4 declared step 3 complete on the strength of the §1.1 harness and its five
routes. Method::Protected 0.0.4's own test then died with SIGSEGV 3 times in 3,
and a bare `has %!hash` hammered from three threads for two seconds died 3 times
in 8 on a release build — in `HashData`'s drop or in `hashbrown`'s `reserve_rehash`
— and the runs that finished reported `.elems` of 697..803 for 702 possible keys.
None of the shapes was in the harness. Four more routes, each found by running a
reduced class under three threads and reading the backtrace:

1. **`%!h{$k}++` / `@!a[$i]--` on a plain (uncelled) container**
   (`exec_inc_dec_index_op`, the final `with_hash_mut` / `with_array_mut`
   writeback). The attribute's container is aliased by the instance and by the
   frame's env, never reaches a cell, and the arm took no guard. Now guarded: on
   the cell when there is one, on the unit-lexical cell for a file-scope `my %h`
   a method reaches by name (a thread whose env was seeded from the cell holds the
   deref'd container, so keying on the node alone put two threads on two
   stripes), else on the node.
2. **The celled arm of the same function.** It reads the element out of the cell's
   container and then restructures it, with no guard at all. Now a read guard and
   a write guard, taken separately and keyed on the outermost cell, never held
   across the `++` itself (`increment_value_smart` can run user code, which §7.4
   forbids under a stripe).
3. **`%!h{$k}:delete`** (`exec_delete_index_named_op`). It unwraps the cell into
   env, removes, and writes back. Now guarded for the whole op by
   `Interpreter::named_root_struct_guard`, which keys the way the other routes do.
4. **Leaf reads** (`.keys`, `.values`, `.kv`, `.pairs`, `.antipairs`, `.elems`,
   `.end`, `.list`, `.Bool`, `AT-KEY`, `AT-POS`, `EXISTS-KEY`, `EXISTS-POS`,
   `.Numeric`, `.Int`) of a `Hash`/`Array`. §8's method funnel guarded only the
   mutators, so a reader walked the backing map while another thread rehashed it.
   `container_lock::is_leaf_structure_read` is the allowlist, taken at
   `method_table::dispatch::call` (every table row) and at
   `call_method_with_values`. It is an allowlist of methods that run no user code;
   a method that takes a callback must never be added.

Acceptance (release build, three threads, 1.5-2 s): the bare `has %!hash`
program 0 crashes in 12 with `.elems` 702 every time (was 3 in 8, 697..803); the
file-scope `my %h` variant 8 in 8 correct (was 6 in 8 crashing or torn);
`%!h{$k}:delete` 0 in 5 (was 5 in 5); `.keys.elems` racing a write 0 in 6 (was
4 in 5); `t/concurrency/concurrent-attr-hash-writes-do-not-corrupt.t` fails 3 in
3 on the previous build and passes 5 in 5 on this one.

### 15.1 Still open

Iteration and callback methods on a shared container — `.sort`, `.map`, `.grep`,
`.gist`, `.Str`, `.raku`, `for %!h.kv` on a fast path — still walk the backing map
with nothing held (measured: `.sort` 2 in 4 runs, `.map` 2 in 4, `.gist` 4 in 4
crash with three threads writing). They cannot take the stripe: a callback, or an
element's own `.gist`, is user code. The sound remedy is a snapshot taken under the
stripe (an O(n) shallow clone of the `HashData`/`ArrayData`, which those methods
already pay) with the method then run on the snapshot outside it; that changes
aliasing for `.map` over an `is rw` element, so it needs its own measurement and
is filed separately.

## 16. Iteration and callback methods run on a snapshot (2026-10-09, #12456)

Resolves §15.1. Once a second mutator thread exists, `.sort`, `.map`, `.grep`,
`.first`, `.gist`, `.Str`, `.raku`, `.perl`, `.fmt`, `.join`, `.reverse`,
`.reduce`, `.min`, `.max`, `.sum`, `.flat` and `.unique` on a `Hash`/`Array`
(`container_lock::is_snapshot_read`) take a shallow clone of the backing
`HashData`/`ArrayData` while holding the stripe, release it, and run on the clone
(`shared_snapshot`; wired at `call_method_with_values` and `method_table::dispatch::call`).
The stripe is therefore never held across user code (§7.4 intact). Elements are
cloned `Value`s, so an element that is itself a shared cell stays shared.

Trade-off: a `.map`/`.grep` callback that writes through an `is rw` element of a
*shared* container now writes into the snapshot, not the live container. Programs
with no second thread are unaffected. A racing iteration already had no defined
answer; a lost aliasing write in that case was judged better than a crash.

Acceptance (release, three threads inserting for 1.5 s): `.sort`, `.map`, `.gist`
on `%!h` 0 crashes in 4 each (were 2, 2 and 4 of 4). Pinned by
`t/concurrency/concurrent-attr-hash-iteration-does-not-corrupt.t`.
Not measured: `for %!h.kv` on a fast path (separate look needed).

Measured on 2026-10-12 (#12483), release build: three threads inserting into
`has %!h` for 1.5 s while each runs a `for` over it. `for %!h` crashed twice in
at most 10 runs (SIGSEGV in `HashData::typed_key` under `hash_live_pairs`). The VM's `for`
dispatch walked the keys of the live map with nothing held. It now walks them
under the container stripe; building the live pairs runs no user code, so §7.4
holds. `for %!h.kv`, `.keys`, `.values` and `.pairs` go through the method
funnel (`is_leaf_structure_read`), and `for @!a` with a concurrent `push` did not
crash. 0 of 16 runs crash afterwards. Pinned by
`t/concurrency/concurrent-attr-hash-for-loop-iteration.t`.

### 16.1 `.map`/`.grep` on an Array write back into the live container (2026-10-12, #12484)

Retires the §16 trade-off for Arrays. `shared_snapshot` keyed on
`multi_mutator_threads_live()`, which is process-wide, so after any `start` a
`for @a.grep(* > 2) { $_ = 0 }` on an array no other thread had ever seen wrote
into the snapshot and left `@a` unchanged (Rakudo: `[1 2 0]`).

`.map` and `.grep` on a non-shaped Array no longer take a snapshot
(`container_lock::snapshot_read_receiver`). They still never walk the live node
with nothing held:

- `MapGrepItems::Live` reads the item vector (`len`, `get`, `slice`,
  `with_items`) under the container stripe;
- `grep_over_array_promoting_range` copies its range under the stripe, runs the
  callback with nothing held, then takes the stripe again for the hole check
  and the in-place promotion of matched slots to element cells;
- `publish_rw_map_writeback` stores the `.map` write-back under the stripe, and
  the native rw map loop copies its chunk out under it instead of borrowing the
  live vector across the callback.

None of these guarded regions runs user code, so §7.4 holds. The write-back can
land on a slot another thread replaced between the read and the store; that is a
racing iteration with no defined answer, as in §16, but it is a write to the live
container, never a lost one. Hashes, shaped arrays and the other §16 methods keep
the snapshot. The stripe is keyed on the node address (`acquire_for(None, ..)`),
as `shared_snapshot`'s was. Pinned by
`t/concurrency/concurrent-map-grep-rw-writes-reach-live-container.t`.

`.first` on a non-shaped Array joined the exemption on 2026-11-14. It answers
the matching element's own container, so `my $x := @a.first(* > 1); $x = 9`
writes `@a`, and a snapshot handed out a slot of the copy instead. Red's CHECK
compiler rewrites every `.first` call through such a binding, and any `start`
earlier in the program made the write vanish. Its chunked scan already fetches
each chunk through `array_slot_ref`, which promotes under the stripe. It now
reads the length under the stripe too, and runs the matcher on the copied-out
chunk with nothing held. Pinned by
`t/collections/transform/first-binds-live-element-after-start.t`.

## 17. A celled container is keyed on its cell and its node (2026-10-12, #13016)

§7 keyed the structure lock on the shared `ContainerCell` when a writer reached the
container through one, and on the node otherwise. Two holes followed from choosing one
key:

- A mutating method row (`$c.push`, `@x.splice` on a parameter that a `start` closure
  captured, which makes it a cell) locked the node it had *read*, while the element store
  through the same cell (`$c[$i] = v`) locked the cell. The two never excluded each other.
- A reader handed the container itself, such as argument binding's slice-cell probe
  (`is_multidim_slice_cells`), never sees the cell. It can only key on the node, which no
  writer through the cell locked.

So a writer through a cell now takes **both** stripes: the cell's, and the stripe of the
node the cell holds *at that moment* (`ContainerStructGuard::acquire_pair`, used by
`acquire_for(Some(cell), container)`). The node is re-read from the cell, because another
thread may have re-seated the cell since the receiver was read. A pair is always taken in
stripe order, and a single-key acquisition waits for nothing while holding a stripe, so
the scheme stays deadlock-free. The Mut-row entry (`method_table::dispatch::invoke_mut`,
`ReceiverPlace::binding_cell`) and `celled_array_mutate` use it. The binding probe takes
the node stripe.

Measured on a debug build, 6 runs each, `main` → this slice:

| Shape | `main` | This slice |
| --- | --- | --- |
| `$c := @a`, 8 threads mixing `$c[$k] = $k` with `$c.push`/`$c.shift` | 6/6 crash | 0/6 |
| A parameter array passed to a routine while others `push`/`shift` it | 6/6 crash | 0/6 |
| The same, with `splice`, inside a nested routine | 6/6 crash | 1/6 |

Pinned by the `container_lock` unit test
`a_celled_container_locks_both_its_cell_and_its_node`.

### 17.1 Still open

- The remaining crashes are `Gc::drop strong-count underflow` (on the main thread, in
  `apply_rw_bindings_to_env` or `apply_pending_rw_writeback_slow`) and nanbox `classify`
  panics. They mean a `Value` slot is being copied or overwritten without its refcount
  being taken, probably the raw-pointer slot writes of `descend_container_ref` racing a
  clone out of the same cell. This is #13016 item 1, still open.
- #13016 item 2 cannot race. Since #11242, `SeqBody`'s generations are published as
  immutable `Arc<Vec<Value>>` generations behind an `AtomicPtr`, and a reader never touches
  the graveyard `Vec` that a publisher pushes onto (`value/seq_body/generations.rs`).

## 18. A cell's whole value is stored and cloned under its stripe (2026-10-13, #13016)

Resolves §17.1's first item. The underflow was not the descend pointer racing a clone of
its own: it was a store that held only the cell's mutex. When a routine returns, its `@x`
parameter's final value is written back into the caller's cell
(`apply_rw_bindings_to_env`, `*cell.lock() = updated`). A worker's `@x.push`/`.splice`
mutates the same slot through `descend_container_ref`'s pointer, holding the cell's stripe
and not its mutex. Each side dropped the node it replaced, so the node was released twice.
`rust-gdb` on a one-thread `rd(@x); @x.splice(...)` loop shows the writeback firing on every
`rd` call.

The mutex and the stripe are two locks over one slot, and §7.4 had every *mutating* funnel
take the stripe. So the slot's two other kinds of access now take it too, each through one
primitive:

- `ContainerCell::store(v)` replaces the whole value under the stripe, then the mutex. Every
  `*cell.lock().unwrap() = v` in `src/` (about 30 sites) goes through it.
- `ContainerCell::load()` clones the value under the stripe, then the mutex. Every
  `cell.lock().unwrap().clone()` of a `ContainerCell` (about 80 sites) goes through it.
  `Value::with_deref` / `into_deref` already did this (§7.4).

Both are leaves, so §7.4 still holds. A store that runs while this thread already holds a
stripe is a no-op acquisition, which is the known hole §7.4 accepts.

Writers through a cell had a second gap. `invoke_mut` (and `celled_array_mutate`) read the
held node, released the cell stripe, then took the cell-and-node pair. A writer on another
thread could re-seat the cell in between. The node stripe then covered a node nobody was
writing, and an argument-binding probe (`is_multidim_slice_cells`) that keyed on the new node
saw it torn. `ContainerStructGuard::acquire_for_celled` / `acquire_for_cell_holding` re-read
the node under the pair and retake it until the two agree. `named_root_struct_guard` (the
element store and `:delete` of a celled variable) keyed on the cell alone; it now takes the
pair too.

`t/concurrency/concurrent-param-array-reader-families.t` is #13016's acceptance harness. Eight
threads share a parameter array captured from a nested routine; four restructure it
(`push`/`shift`, `splice`, `:delete` plus store, `unshift`/`pop`), and four read it, both
directly and through a routine call that writes `@x` back. It found five more unguarded leaf
readers, now guarded:

- `to_string_value`'s Array/Hash arms take the node stripe.
- Prefix `~` renders a `shared_snapshot`, as `.Str` does (§16).
- The `@a[$i]` fast path takes the node stripe.
- A `for` loop over a live array reads each item and its length under the stripe, plans its
  element aliases over a snapshot, and promotes an element (`array_slot_ref` /
  `hash_slot_ref`) under the stripe.
- The topic writeback's probe and copy of the source node run under the stripe.

Measured on a debug build, `main` → this slice:

| Shape | `main` | This slice |
| --- | --- | --- |
| §17.1's nested-routine `rd(@x)` / `splice` repro | 5/8 crash | 0/12 |
| The same in a `use Test` file | 1/6 | 0/12 |
| `rd(@x)` while others push, final count | 1/5 crash | 0/6, count exact |
| The reader-family harness (9 tests), written for this slice | not run | 0/10 |

### 18.1 Still open

- `ArrayData::items()` hands out a borrowed slice, so no lock can cover what a caller does with
  it. Each leaf reader of a shared live array is still a funnel of its own, and the harness
  is what finds the next one. The issue's design note still applies: only a guard inside
  `gc_contents_mut`, or an owner check once `MULTI_MUTATOR_THREADS` is set, cannot miss a
  shape. Tracked as #13079.
- The topic writeback (`write_back_for_topic_item`) and the rw parameter writeback still
  rebuild a copy of the source and store it whole. Under a concurrent writer that loses the
  other thread's update. It is no longer a crash, but it is still a wrong answer. Tracked as
  #13078.

### 18.2 The chained store's probes hold the root's stripe (2026-10-13, #11538)

#11538's intermittent `Gc::make_mut strong-count underflow` in
`t/concurrency/concurrent-nested-subscript-store.t` now has a repro. Sixteen threads, each
storing `%h<k>[$i] = 1` 500 times through a named sub, die about once in 35 debug runs with
`double free or corruption (out)`. The crash is in `chained_element_store_proxy`, a read-only
probe that walks the root and its inner level before the store. The chained store itself
resizes the inner array in place under the stripe of the *root* (`acquire_for` on the descended
root). The probes ran before that, with nothing held: the `Proxy` probe, the `Pair` and
`is default` peeks, `prepare_bound_cell_for_chained_store`'s peek, and the typed-autoviv check.
So a probe could clone an element out of a `Vec` that another thread was reallocating.

They now hold the root's stripe (`chained_root_guard`; cell and node for a celled root, as the
writer keys it). All of them are leaves; the `WhateverCode` index resolution, which runs user
code, stays outside. The repro is 0 in 180 runs after this slice and 2 in 74 before it.
Pinned by the 16-thread blocks added to the test file.

## 19. Hash readers: the `%h` harness and nine more funnels (2026-10-13, #13079)

`t/concurrency/concurrent-param-hash-reader-families.t` is the `%h` twin of §18's array
harness. Eight threads share one parameter hash: four restructure it (insert/delete,
overwrite, delete-and-re-add, `.push`) and four run one of 31 reader families, directly and
through a routine call. Nine families crashed on a debug build before this slice, with nanbox
`classify` panics, `double free` aborts and SIGSEGV. Each crash was a walk of a map that
another thread was rehashing:

| family | funnel | fix |
| --- | --- | --- |
| `my %c = %x` | `coerce_hash_var_value`'s entry probes | `shared_snapshot` on entry |
| `%x{*}` | the zen arms of `exec_index_op_with_positional` | node stripe around the walk |
| `.gist`, `eqv` (through `value_has_proxy`) | `value_has_proxy_seen`'s Array/Hash arms | node stripe |
| `\|%x` | `exec_make_slip_op` | `shared_snapshot` before the item walk |
| `.Map` | `to_map`'s decont walk (and `to_hash`'s Array arm) | node stripe |
| `.clone` | the method dispatch | `clone` joins `is_snapshot_read` |
| `%(%x)` | the debug-build site-lane cross-check rendering the answer | node stripe around `gist_value` |
| `eqv` | `eqv_inner`'s Array/Hash arms | `acquire_for_both`: both nodes' stripes, in stripe order |

`.Hash` and `.Map` are deliberately **not** snapshot reads. On a Hash they answer the receiver
itself (`%h.Hash<b> = 2` writes `%h`, as in raku), and a snapshot would quietly break that
identity once a thread exists. The test file pins it.

### 19.1 Still open

This is still the funnel-by-funnel pattern that #13079 asks to replace. The array harness,
extended the same way (`tmp`-only, not landed), still crashes in the general subscript path
(`@x[1..3]`, `@x[0,1,2]`, `@x[*-1]`), in `.List`/`.Array` (`array_holes.rs`), `.sort`,
`.head`/`.tail`, `.kv`/`.pairs`, `(elem)`, `.max`, `my @c = @x`, and in `eqv`, which reaches
`vm_comparison_order_ops.rs` for arrays and not `eqv_inner`. The structural fix (§18.1's
options: a guard inside the node accessor or `gc_contents_mut`, or a closure-based
`with_items`) remains #13079's goal. It is also #13078's prerequisite: an in-place celled push
is safe only once no reader walks a shared node unguarded.

## 20. A read of a shared container runs on a snapshot by default (2026-10-13, #13079)

Resolves §19.1 for arrays. The array harness, widened to the `%h` file's 44-family shape,
crashed in 22 families on a debug build (`range start index N out of range for slice of length
0`, nanbox `classify` panics, a `sort_by` total-order panic). Backtraces put the 22 behind
about fifteen different readers, reached through four method entries and seven VM ops, so a
guard per funnel was not going to converge.

§18.1's two structural options were both measured against the code and rejected for this slice:

- **A guard inside the node accessor or `gc_contents_mut`.** `ArrayData` dereferences to
  `[Value]`, and readers index, iterate and `len()` that slice directly (`items.iter()`,
  `items[i]`) at far more sites than the 87 explicit `items()` calls. No lock taken inside the
  accessor can cover a borrow the caller keeps, and a guard in `gc_contents_mut` excludes
  writers from each other, which the stripe already does; the hazard is the unguarded reader.
- **A closure accessor `with_items(|s| ..)`.** Correct, but it means rewriting every one of
  those borrowing sites at once. It stays the long-term shape if the reader side ever needs to
  be complete by construction.

Decided instead: invert the default. `value::container_read` (split out of `container_lock`)
owns the reader policy, and every method funnel asks it the same question:

- `reads_live_receiver(method)` names the methods that run on the LIVE receiver: the mutators
  (`is_container_mutator`, held under the stripe as before), the leaf reads
  (`is_leaf_structure_read`, under the stripe), the identity answers (`.self`, `.item`,
  `.cache`, `.eager`, `.VAR`, `.Hash`/`.Map`; `.list` is a leaf read), metadata reads that touch
  no element (`.WHAT`, `.defined`, `.of`, ...), and the four methods that write through the
  receiver while running user code (`BIND-POS`, `BIND-KEY`, `classify-list`, `categorize-list`).
- Every other method on a shared `Array`/`Hash` receiver runs on a `shared_snapshot`, except
  `.map`/`.grep` on a non-shaped Array (§16.1). Before this slice that was an allowlist of 18
  names; a reader added later is now safe without being listed.

The funnels that apply it: `method_table::dispatch::call` and `call_method_with_values` (as
before), plus the two that bypassed them: the cascades under `try_native_method`
(`try_native_method_raw`) and the lever-A natives in the compiled mut-call tail
(`compiled_mut_resolved_dispatch`: `.first`, `.min`/`.max`, `.Set`/`.Bag`, `.Seq`, ...). The
mut tail's fallback keeps the live receiver, because it may write the receiver back.

The readers that are not method calls are guarded at the primitive or the op:

| Reader | Guard |
| --- | --- |
| `ListGen::pull_one` (the lazy `.kv`/`.pairs`/`.values`/`.keys`/`.batch`/`.flat`/`.tree` views) | node stripe per pull; the views keep handing out live element containers |
| `value_to_list` (both copies) | node stripe around the copy |
| `eqv_values` | `read_operand` (snapshot) after the user-candidate and laziness checks |
| `pop_set_operands` (every set operator) | `read_operand` |
| `Z` / `X` | `read_operand` |
| a hyper operator (not an assigning one) | `read_operand` |
| `resolve_bound_array_elements` (list-assignment source, `say`, `~`) | `read_operand` |
| `:exists` probe | node stripe |
| the general subscript path's Array arms | node stripe, or a snapshot when a `WhateverCode` index runs user code in the arm |

`read_operand` is used only by ops that are already linear in the operand, so the copy does
not change their order. `.sort` also decontainerizes each element once before sorting: a bound
element cell written by another thread mid-sort made the comparator inconsistent, which Rust's
`sort_by` answers with a panic.

The trade-off is §16's, widened: once a thread exists, a method that hands out element
containers of a snapshot (`.first`, `.head`, `.reverse`) can lose an aliasing write that races
another thread. Measured, the single-threaded-after-a-`start` aliasing shapes (`@a.first(*>1) =
9`, `@a.head = 0`, `$_ *= 2 for @a.values`, `.kv` with `is rw`, `.pairs`, `for @a`) still
answer as raku does; the test file pins `.values`/`.kv` and `.list` identity.

Measured, debug build, 4 runs of each family alone (`main` -> this slice): 22 of 44 families
crashing -> 0 of 44. The release build passes both reader-family files 3 of 3. The
single-threaded cost is the gate's relaxed load: `scripts/bench-det.sh` instruction counts
(release, `main` / this slice) are bench-fib 3,114,353,509 / 3,114,344,808, bench-tak
2,998,892,430 / 2,998,879,791 and bench-array 220,278,415 / 220,236,190, with identical
allocation counts; the JIT-on rows agree to the same digits.

### 20.1 Still open

- The reader side is complete only by convention: a new reader that walks an `ArrayData`
  outside these funnels (a new VM op, a new `ListGen` variant) is unguarded until a harness
  finds it. A `with_items` accessor would make that impossible, at the cost of rewriting the
  borrowing sites.
- #13078 (the in-place celled push) can now be reconsidered: the reader-family harnesses no
  longer find an unguarded walk of a shared node. Done in §21.

## 21. A celled array's push is written in place (2026-10-13, #13078)

`celled_array_mutate` (every `push`/`unshift`/`append`/`prepend`/`pop`/`shift`/`splice`
on a `my @a` bound to a decl-site cell) and the `ContainerRef` arm of `exec_array_push_op`
wrote through `Gc::make_mut`. Other holders of the cell's node are routine: the worker's
slot, a parameter bound to the node, a `for` source, an element store's copy. With any of
them alive, `make_mut` copied the node and appended to the copy, so the push was lost. That
happened without a race, too: `my @a = ^3; await start { @a[0] = 5; @a.push(1) }` printed
`[5 1 2]`, where raku prints `[5 1 2 1]`.

Both now write in place (`gc_contents_mut`) while holding the cell's stripe, the node's
stripe and the cell's mutex. The push arm also follows the cell's alias chain first
(`value_cell_of`) and takes the stripes it lacked. This is rakudo's model: a VMArray grows
in place. MoarVM keeps it memory-safe by freeing the old slots only at a safepoint; mutsu
relies on §20's readers instead, which hold the stripe or read a snapshot.

**Maintainer decision.** Without `make_mut`, an unguarded reader is no longer protected by
the copy, and AGENTS.md reserves that weakening for the maintainer. The maintainer approved
it on 2026-10-13, on the grounds that rakudo has the same semantics and §20 guards the
readers. §20.1's caveat applies in full: a future reader that walks a shared `ArrayData`
outside §20's funnels can now crash rather than read a stale copy.

Measured on a debug build. Each of the four single-thread shapes and the two 4-thread races
(a mutating and a read-only callee racing `push`, expecting 1010) failed 6 of 6 before this
change and pass 5 of 5 after it (`t/concurrency/concurrent-celled-push-is-not-lost.t`). The
array, hash and container-mutation harnesses pass 3 of 3.

## 22. A pure `.pick`/`.roll` reads the live receiver under the stripe (2026-11-13)

§20's snapshot default made every `.pick`/`.roll` on a shared Array a whole-node copy:
once any thread existed, `@words.pick` on an 18278-element array cost ~400 µs instead of
~1 µs (callgrind: 56% of the time in `ArrayData::clone`, 43% in dropping the copy).
Method::Protected's test, which picks one word per hash update on three threads, ran 92 s
against rakudo's 7 s.

The snapshot exists so user code never runs while a stripe is held. A method-table row
with no interpreter (`Handler::Pure`/`Narrow`/`Named`) cannot run user code. `.pick` and
`.roll` hand out copies of a few elements, never a view of the node. So in
`method_table::dispatch::call`, such a row of `.pick`/`.roll` is a leaf read: it takes the
receiver's stripe and runs on the live node (`container_read::is_element_sample_read`). The
Callable-count rows (`.pick(&count)`, `Handler::Interp`) run user code, so they still take
the snapshot. Elsewhere the name-based policy is unchanged, because those funnels do not
know which implementation will answer.

The rule is per name and per handler, not "every pure row is a leaf read". A pure row may
answer a value that shares the receiver's node (`.List`, a lazy view). Run on the live node,
that value would be an unguarded reader of a shared `ArrayData` (§20.1).

Measured, release: `@a.pick`/`.roll` after a `start` went from 62 µs (20000 elements) to
1-4 µs. Method::Protected t/01 went from 92 s to 26 s; the remainder is the wrapped method's
call floor (#12875). `t/concurrency/concurrent-shared-array-pick-roll.t` pins `.pick` during
a concurrent push and the Callable-count form.
