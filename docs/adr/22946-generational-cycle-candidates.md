# ADR-22946: The cycle collector scans each live candidate once per heap doubling, not once per collect

- **Status**: Accepted (2026-12-21, approved by the maintainer)
- Date: 2026-12-21
- Issue: [#22946](https://github.com/tokuhirom/mutsu/issues/22946) (also measured in
  [#22926](https://github.com/tokuhirom/mutsu/issues/22926))
- Related: [ADR-0001](0001-gc-strategy-and-phasing.md) (refcount plus a Bacon-Rajan cycle
  collector), [ADR-0003](0003-default-on-gc-trigger.md) (the adaptive size trigger this ADR
  replaces), [ADR-19599](19599-call-operands-are-borrowed-and-a-gc-node-has-one-count.md) (a GC
  node has one count; the candidate buffer holds `Weak`s — D3 here supersedes that part),
  [ADR-22816](22816-recycle-dying-plain-object-nodes.md) (node recycling, which a `Weak` entry
  blocks), [ADR-22739](22739-method-level-specializing-tier.md) (its Trie row waits on this)

## Decision question

Every collect re-runs trial deletion over every candidate that is still alive, and on
allocation-heavy programs almost every candidate is a long-lived node that the previous collect
already proved live. Should the collector split candidates into young and old, scan old ones
only when the old population has doubled, stop buffering plain containers at every release, drop
the `Weak` candidate entries, and scan over a flat index instead of `Arc` handles?

## 1. Context

### 1.1 What the collector costs now

Anton's application benchmarks, PGO build of main 8e8650b7, 4-core container, GC on vs
`MUTSU_GC=off` (counters from `MUTSU_VM_STATS=1` and `MUTSU_GC_LOG=summary`):

| bench | collects | pause total | max pause | traced nodes | reclaimed | wall, on vs off |
|---|---|---|---|---|---|---|
| Trie-creation | 22 | 5.83 s | 1,268 ms | 4,340,665 | 0 | 24.38 s vs 17.74 s (+37%) |
| Trie-creation-native | 53 | 0.27 s | 69 ms | 412,608 | 12 | +19% |
| Grid-graph | 6 | 0.38 s | 92 ms | 621,737 | 1,203 | +8% |
| Quantile | 3 | 0.23 s | 95 ms | 361,774 | 3 | +8% |
| File-imports | 2 | 0.01 s | 6 ms | 21,008 | 166 | +18% |
| the other 9 | | ≤ 0.13 s | | | | ≤ 6% |

- No benchmark reclaims anything during its run except 1D/nD/Balance/Geographic (10k-45k nodes).
  Every collect on Trie-creation and Grid re-proves the whole live structure: Grid traces
  120k nodes (the graph) six times.
- The wall difference beyond the pauses is the release-time registration: ~0.8 s on
  Trie-creation (9.13M pushes, 85M dedup hits), ~0.5 s on Trie-creation-native, ~0.28 s on
  File-imports. Callgrind on a 10k-word Trie: +8.7% instructions with the GC on, 5.1% of it in
  the collect.
- RSS is higher with the GC on: Grid 219 MB vs 148 MB. A `Weak` entry keeps a dead node's
  `ArcInner` allocated until the next drain or a full-shard prune.
- A traced node costs ~1.5 µs: each of the five passes (seed, mark gray, scan, scan black,
  collect white) builds a `Vec` of child `Arc`s per node, so every edge pays several atomic
  increments and decrements, and the nodes are scattered across the heap.

### 1.2 What the others do

- **rakupp 5.12** (`src/Cycle.cpp`, book chapter 12 "Freeing cycles"): the same refcount plus
  synchronous Bacon-Rajan. Only objects become candidates at release (a tag bit in the count
  sends their releases out of line); arrays, hashes, Pairs and cells are noted at scope exits;
  a class whose attributes can only hold values is never tracked. Candidates are raw pointers
  with their index stored in the body, removed on free. A collect starts at 1,024 candidates and
  doubles the trigger after an unproductive one (max 2^20). Each candidate walk is capped at
  1,024 nodes. On Trie-creation: 9 collects, 974k nodes walked, 0.54 s.
- **MoarVM**: generational tracing. A nursery collect costs what survives the nursery; a full
  collect runs only when the bytes promoted since the last full collect exceed
  max(20 MB, 20% of RSS) (`is_full_collection` in `src/gc/orchestrate.c`). Total full-collect
  work is amortized linear in allocation.

mutsu's collect has neither bound: its cost is the live candidate population, every time.

### 1.3 Prototype measurements

Profiling build, Trie-creation (full script), pause total of one run. Patch kept as the
project file `perf-prototypes/gc-generational-candidates.patch` (prototype quality: env-gated,
not for merging).

| variant | pushes | pause | traced |
|---|---|---|---|
| main | 9.13M | 6.1 s | 4.3M |
| rakupp's per-candidate walk cap (1,024) | 9.13M | 5.7-7.5 s | 4.3M |
| old candidates wait until the old pool doubles | 9.13M | 3.9-4.2 s | 3.1M |
| + old nodes are a boundary in a minor collect | 9.13M | 3.7-4.5 s | 2.8M |
| Hash/Array/cell/Pair not buffered at release | 2.50M | 2.7 s | 1.7M |
| both | 2.53M | 2.3 s | 1.5M |

The walk cap does nothing here: each trie node is its own candidate and each walk is small. What
costs is the number of live candidates scanned per collect, times 1.5 µs. The two policy changes
take the scanned population from 4.3M to 1.5M; the per-node cost has to fall too (D4) to reach
rakupp's 0.5 s.

## 2. Decision

### D1. Young and old candidates

- A node that a collect revives (`scan_black`) becomes **old** (one header bit, set after the
  collect so the passes of that collect see a consistent boundary).
- A **minor collect** scans only young candidates. A drained old candidate goes to the **old
  pool** and keeps its `buffered` flag, so its later releases dedup against it.
- In a minor collect an old node is a **boundary**: the walk does not enter it and does not
  count edges into it. An uncounted edge can only make a node look externally held, so the
  boundary can delay reclaiming garbage, never free a live node (the same argument as
  rakupp's pinned nodes).
- A **full collect** scans the old pool together with the young candidates and enters every
  node. It runs when the old pool reaches twice its live size after the previous full collect
  (at least the young trigger), and at program end. The full-collect work is then geometric in
  the old population, the property MoarVM gets from its 20%-of-RSS rule.

### D2. Which releases buffer a candidate

- At release, only nodes that can close a cycle through identity are buffered: instances,
  closures (`Sub`), binding cells (`ContainerRef`), promises and channels, lazy lists.
- `Array`, `Hash`, `Pair` and `ContainerCell` nodes are buffered where a program drops one that
  is still held elsewhere: a frame's or block's locals at scope exit, an element, attribute or
  variable store that overwrites one, and `:delete`, `.shift`, `.pop`, `.splice` results that are
  sunk. The acceptance list is rakupp's eight drop shapes (reassign an outer variable, replace an
  array element, `:delete`, `@a = ()`, a sunk `N.new.link`, `.shift`, overwrite an attribute, the
  result list of a `.map`) built from containers only, plus mutsu's existing GC tests.
- A class whose attributes (with its parents' and roles') can only hold values (natives, `Int`,
  `Num`, `Str`, `Bool`, `Rat`, enums) is not buffered; the verdict is cached on the class. As in
  rakupp, this errs only toward a leak for value-type subclasses with node attributes.

### D3. The candidate buffer holds raw pointers

The buffer holds `*const GcBox<dyn Trace>` plus the slot index in the node header. When a
buffered node's count reaches zero, the release path removes it from its shard (swap-remove,
the shard lock it already takes to push) before the node is freed. A dead node therefore frees
its memory at once, the trigger counts live suspects only, and the capacity prune goes. This
supersedes the "candidates are `Weak` handles" part of ADR-19599 D3; the one-count rule stays,
and the collector still takes no strong handle before the world is stopped. A recycled node
(ADR-22816) is never buffered, since it is unlinked before recycling.

### D4. One flat index per collect

Under the stop-the-world, the seed pass writes the reachable subgraph once into a flat table:
node pointer, scratch count, color, and a slice of child indices. Mark gray, scan, scan black
and collect white run over indices, with no `Arc` clone or drop per edge and no per-node `Vec`.
Only the white nodes are turned back into handles for `reclaim`. Target: ≤ 0.3 µs per traced
node on Trie-creation (now ~1.5 µs).

### D5. Triggers

A minor collect runs when the live young candidates reach the trigger (BASE 16,384, as now).
A minor collect that reclaims nothing doubles the trigger, up to the current MAX; one that
reclaims resets it to BASE. The full-collect rule is D1's. This replaces ADR-0003's
`clamp(BASE, 2 × survivors, MAX)`, which compared live survivors with a buffer length that
counted dead entries (#22926).

### D6. Switches

`MUTSU_GC_GEN=off` makes every collect a full collect (today's behaviour, minus D2-D4) for A/B
and bisecting. `MUTSU_GC_EVERY_*` stress modes run full collects. `MUTSU_GC_LOG` prints `minor`
or `full` per collect and the old-pool size.

## 3. Consequences

- Expected, from §1.3 and the pause/registration split in §1.1: Trie-creation 24.4 s → about
  19 s (GC overhead +37% → under 10%), Trie-creation-native −10 to −15%, Grid, Quantile and
  File-imports −5 to −15%, and RSS with the GC on no higher than with it off + 10%.
- A garbage cycle that runs through an old node is reclaimed at the next full collect, not the
  next minor one. Its `DESTROY` runs later; Raku makes no promise about that timing, and rakudo
  frees such cycles only at its own full collects too.
- Peak memory can hold up to one old-pool doubling of cyclic garbage that touches old nodes.
  A program that keeps building and dropping large cyclic structures reaches full collects at a
  rate set by its own growth, as under MoarVM.
- D2 moves container registration from one place (`Gc::drop`) to several (scope exit, stores,
  sunk results). A missed site leaks a container-only cycle until program end; the acceptance
  tests above and `MUTSU_GC_VERIFY=1` runs guard it.
- D3 and D4 touch `gc_ptr.rs` and `collect.rs` only; D1 adds one header bit; D2 touches the
  release sites listed above.

## 4. Alternatives considered

- **Cap each candidate's walk (rakupp).** Measured: no effect on Trie-creation (§1.3), because
  the cost is the number of candidates, not the size of each walk. It also leaks cycles larger
  than the cap forever; D1 reclaims them at the next full collect.
- **Raise the size trigger or back off harder only (#22926's first idea).** Fewer collects, but
  each still re-scans every live candidate, so the cost stays linear in live data per collect and
  the worst pause grows with the heap (1.27 s now).
- **Turn the cycle collector off by default.** Trie-creation would run 27% faster, but every
  closure-in-frame and parent-link cycle would leak and `DESTROY` would not run for cycles;
  rakudo frees them.
- **A tracing collector.** Rejected by ADR-0001 (no exact root set over Rust stacks); nothing
  here changes that.

## 5. Open questions

- The exact list of D2 release sites, settled by the eight-shape tests and a `MUTSU_GC_VERIFY`
  run over `t/` and roast.
- Whether a parked node (#19779) is young or old when it is offered again; the first slice
  treats it as young.
- Whether the full-collect rule should also look at RSS growth (MoarVM's 20%), for programs
  whose old pool stays small while their garbage is large.
