# ADR-22816: Recycle a dying plain object's node through a per-thread free list

- **Status**: Accepted (tokuhirom, 2026-12-20)
- Date: 2026-12-20
- Issue: [#22816](https://github.com/tokuhirom/mutsu/issues/22816) (instance creation and drop cost)
- Related: [ADR-19510](19510-an-instance-is-one-allocation.md) (an object is one GC node with
  its slots inline), [ADR-0001](0001-gc-strategy-and-phasing.md) (refcount plus a cycle
  collector), [ADR-19599](19599-call-operands-are-borrowed-and-a-gc-node-has-one-count.md) (a GC
  node has one count; the collector's candidates are `Weak` handles), [ADR-9291](9291-nqp-shaped-code-runs-on-the-raku-fast-paths.md) K7 (the
  `nqp::create` row that found this issue)

## Decision question

When the last handle to an ordinary object dies, should its heap node be kept on a per-thread
free list and handed to the next construction of an object with the same class layout? The kept
node would have its attribute values released, but its allocation, its `Arc` and its layout
would be kept. The alternative is to tear the node down and `malloc` a new one each time, as
today.

## 1. Context

### 1.1 What an object's life costs now

#22846, #22851 and #22853 trimmed the create and drop paths. After them, a loop of
`$t = nqp::create(P)` (`class P { has $!a; has int $!b }`, TRIR, profiling build, callgrind
slope) costs 1,127 instructions per object, about 82 ns. Rakudo takes 13 ns. The
allocation and drop part is about 650 instructions, spread across many functions:

| part | Ir per object |
|---|---|
| template clone (`AttrMap::clone`: layout `Arc` increment, two slot values, inline array init, pristine and detach bits) | 138 |
| node build (`Gc::new_with`, `InstanceAttrs::new_fresh`, id mint, header, lock and side init) | ~90 |
| `malloc` + `sdallocx` + `__rust_alloc`/`dealloc` + `arcinner_layout_for_value_layout` | ~85 |
| drop chain (`release_nested` depth guard, `Gc::drop`, `Arc::drop_slow`, `AttrMap` drop glue incl. layout `Arc` decrement, `release_gc`) | ~200 |
| `nqp_create` dispatch (memo hit) | ~93 |

No single function costs more than ~140. Trimming each further buys a few percent. The close
condition of #22816 is 34 ns, about 300 instructions for the whole loop iteration. That needs
the node's lifecycle to change shape.

A bare `P.new` loop (2,693 Ir) and every `.new(k => v)`, `.bless` and `nqp::create` pay the same
allocation and drop part.

### 1.2 Why the node can be reused safely

A node is an `Arc<GcBox<InstanceAttrs>>` (`crates/mutsu-core/src/gc/gc_ptr.rs`). When the
last `Value` word holding it is released, `release_gc::<InstanceAttrs>` takes the `Gc`, and
`Gc::drop` checks `Arc::strong_count == 1`. If so, it runs `finalize` and frees the node.

At that point, if `Arc::get_mut` also succeeds (strong 1, **weak 0**), nothing else in the
process can name the node:

- every `Value` and `Gc` handle is a strong count;
- the cycle collector's candidate buffer and `WeakGc` hold weak counts, so any of them makes
  `get_mut` fail;
- the collector only reaches nodes through handles, and a stop-the-world collect waits for
  this thread (the same argument `Gc::drop` already relies on for "a count of 1 is exact").

So the allocation can be re-initialized in place, as if it were a fresh `malloc` result. Code
that keyed a cache on a dead object's address is already wrong today: jemalloc's thread cache
hands the same address back to the very next allocation of that size class.

## 2. Decision

### D1. What is recycled

A node is recycled when, at the last strong handle's release, **all** of these hold. Each is a
field read on the node:

- `Arc::get_mut` succeeds (strong 1, weak 0);
- the node is an owner (`InstanceHome::Own`), not an alias;
- `queue_destroy` is false (no DESTROY to run) and `registered` is false;
- the side state (`ObjectCore::side`) was never allocated and no lazy source is pending;
- the attribute map has a layout, its slots are inline (≤ `INLINE_SLOTS`), and `extra` is
  empty;
- the GC header is unbuffered.

Any other node is freed as today.

### D2. What dying does to a recycled node

The node's attribute values are released **at death, as today**. Every slot value is dropped
(`release_nested` still bounds the depth). DESTROY and refcount semantics of the objects it
referenced are unchanged. The node itself, with its layout `Arc` and its slot buffer's length,
is pushed onto this thread's free list.

### D3. The free list

There is one thread-local list per class layout (`Arc<ClassLayout>` pointer identity), bounded
per layout and in total (a few dozen nodes per layout, a fixed small number of layouts; past
either bound the node is freed). The list holds owning `Arc`s, so a thread's exit frees them
through the thread-local's destructor. Nothing crosses threads: a node freed on thread B goes
to B's list.

### D4. What construction does with a recycled node

`make_instance_from_template` and the construction kernel's direct paths (the ones that start
from a class's slot template) first pop a node for the template's layout. On a hit, they
re-initialize it in place:

- a fresh id from `next_instance_id`, and the class name;
- every slot cloned from the template;
- pristine bits copied from the template, and detach bits cleared;
- the `finalized` and `lazy_pending` flags cleared;
- `queue_destroy` decided by `destroy_applies_at_birth`, as `InstanceAttrs::build` does;
- a fresh GC header.

On a miss they allocate as today. One function, the node's re-initializer, owns the list of
fields so that a field added to `InstanceAttrs` cannot be forgotten. A debug assertion compares a
recycled node with a freshly built one.

### D5. Switch

`MUTSU_INSTANCE_RECYCLE=off`, read once, disables D2–D4: every node is freed and allocated as
today. It is for bisecting a suspected recycling bug, not a tuning knob.

## 3. Consequences

- Each recycled object lifecycle avoids `malloc`/free, the `Arc` teardown and set-up,
  `arcinner_layout_for_value_layout`, and the layout `Arc` increment and decrement. The
  estimate is ~150–200 fewer instructions per object, out of ~650. A churn loop
  (`nqp::create` or `.new` in a loop that overwrites the variable) recycles every iteration.
  A program that keeps its objects alive allocates as before, plus one failed pop per
  construction (a thread-local probe).
- Memory: at most the bounded lists' worth of dead nodes per thread stays allocated.
- The cost of dying gains the eligibility checks (field reads on a node already in cache).
  A node that fails them is freed as today.
- Reaching the 34 ns close condition also needs the per-iteration costs outside the object
  (the TRIR loop and the `$t =` store, ~380; the class operand, ~100). Those are separate
  issues. This ADR addresses the object's own lifecycle.

## 4. Alternatives considered

- **Keep trimming the existing path.** Each remaining function is under ~140 instructions. The
  last three PRs took the object part from ~1,100 to ~650. A fourth such pass would buy tens of
  instructions, not hundreds.
- **A nursery / bump allocator for young objects** (what MoarVM does). It needs a moving or
  generational collector. ADR-0001 keeps refcounting with a cycle collector, and a moving GC
  stays rejected without a new ADR. Out of scope.
- **A typed arena (slab) per layout, with nodes freed back to the slab.** This replaces only
  `malloc`. The `Arc` teardown, the layout increment and decrement and the node re-build stay.
  Recycling the whole `Arc` keeps all of those.
- **Recycle in `Gc<T>` generically.** Only `InstanceAttrs` has both the churn and a cheap
  re-initializer. A generic hook would put a branch on every `Gc` drop of every type.

## 5. Open questions

- The per-layout bound and the total bound: start small (e.g. 32 per layout, 16 layouts) and
  measure on the Anton benches (Grid-graph's `HeapNode`, Trie-creation).
- Whether the construction kernel's argument paths (`run_ctor_kernel` with stores) should pop a
  node too. They clone the template and then store into it, so they can, using the same
  re-initializer followed by their stores.
