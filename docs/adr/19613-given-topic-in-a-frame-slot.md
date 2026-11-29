# ADR-19613: A `given`/`with` topic lives in a frame slot; the env `_` insert is the fallback for a body with a by-name reader

- **Status**: Accepted (2026-11-29; approved by the maintainer on
  [#19614](https://github.com/tokuhirom/mutsu/pull/19614))
- **Issue**: [#19613](https://github.com/tokuhirom/mutsu/issues/19613), under
  [#8673](https://github.com/tokuhirom/mutsu/issues/8673) (`bench-json-fast-encode@section+jit`)
- **Related**:
  - [#19585](https://github.com/tokuhirom/mutsu/issues/19585) /
    [#19612](https://github.com/tokuhirom/mutsu/pull/19612): `given $x` binds `$_` to `$x`'s
    shared cell. This ADR builds on that.
  - [ADR-18393](18393-slot-frame-without-env-overlay.md): a call frame is slots, with no `Env`
    overlay per call.
  - [ADR-0018](0018-slot-addressed-lexical-capture-and-env-sync.md): slot-addressed capture.
  - [ADR-0137](0137-typed-ast-visitor-for-analyses.md): an AST analysis implements `Visit`.

## 1. Context

`given EXPR { BODY }` and `with EXPR { BODY }` compile to `Given`. JSON::Fast's `jsonify` runs
one per encoded value:

```
SetLocalRaw(1)                    ; __with_tmp_1 = obj
TagContainerRef(0, Some(1))
Given { body_end, topic_readonly: false, ..., tagged_source: true }
GetGlobal(1)                      ; "_" -- each $_ read probes the env by name
WrapVarRef { name_idx: 1, slot: u32::MAX }
```

At run time, `exec_given_op` (`src/vm/vm_given_when_ops.rs`):

1. inserts `_` into the frame's `Env`. In a light call frame that is the write that allocates the
   overlay (`Env::scoped_child` + `cow_mut`, ~176 allocations per encode run);
2. saves and restores the outer `$_`, its type constraint, its readonly mark, `when_matched`, and
   three `topic_state` fields (`topic_source_var`, `topic_container_source`, `element_source`);
3. on exit, writes `$_` back to the source by name (`write_back_given_topic`,
   `write_back_element_source`). A plain scalar source is also written back *live*, at each
   assignment to `$_`, from several opcode handlers that test `topic_source_var`.

A7 measured about 2.6k Ir per `Given` and about 250 Ir per `$_` read (about 8 reads per value).
On the encode benchmark that is several percent of the row. More important for correctness,
step 3 is a second mechanism next to the container: #19585 was a write that reached the env
`_` and not the by-name writeback. #19612 fixed it by binding `$_` to the source's cell, and
with that, the by-name writeback has nothing left to do for a scalar source.

## 2. Decision

### D1. The body's `$_` is a local slot

When the compiler compiles a `given`/`with` (the statement, the `do` form and the statement
modifier), it declares a fresh local slot for `$_`, as `my $_` does, scoped to the body. While
the body compiles, `local_map["_"]` points at it, so `$_` reads and writes, `.method` on the
implicit topic, and `WrapVarRef` for `f($_)` compile to that slot (`GetLocal`, `SetLocal`,
`WrapVarRef { slot }`). On exit the compiler restores the outer mapping. A nested topicalizer
gets its own slot. Closures in the body capture the slot through ADR-0018's slot-addressed
capture, as they capture any `my` variable.

`Given` / `DoGivenExpr` gain a `topic_slot: Option<u32>` operand. The VM stores the topic into
that slot: the source's shared cell for a writable scalar source (#19612), else the value.
Because the slot is fresh per topicalizer, there is no outer `$_` to save in it.

The same applies to a `for` block's **implicit topic** (`for @a { .say }`, a block with no
signature and no `$_` parameter): the loop body's `$_` is a fresh local slot that the loop stores
each element into, and the env `_` insert is kept only when D2 finds a by-name reader in the body
(scope note on #19614: about 7.8k of the 44.6k `$_` env reads per `bench-json-fast-encode`
workload come from implicit `for` topics).

### D2. The env insert is the fallback, decided at compile time

A `Visit` analysis (ADR-0137) classifies the body as **slot-closed** when nothing in it reads
`$_` by name. These read it by name:

- `when` / `default` and a smartmatch against the implicit topic, until they compile to a slot
  read;
- `m//`, `s///`, `tr///`, `S///` and `~~` with an implicit topic;
- `EVAL`, `CALLER::`, `OUTER::`, `::("...")`, `&?BLOCK`, and symbolic lookup;
- any construct that compiles through a slow path which reads the env `_`.

A slot-closed body emits `Given { topic_slot: Some(s), env_topic: false }`: no env insert, no
`topic_source_var`, no exit writeback. Any other body keeps today's shape and also fills the
slot, so its slot reads stay correct. The set of slot-closed constructs grows one construct at a
time, each with its own test. A misclassification is a wrong answer that a test catches, never a
flaky one.

### D3. The rw route is the cell, nothing else

In a slot-closed body, a write through `$_` goes through the cell in the slot: an assignment, a
sigilless parameter (the light binder's `RelayHeld` already handles a slot that holds a cell),
a closure, or a thread. A read-only topic holds the plain value and carries its readonly mark on
the slot, not on the name, in the way ADR-17376 keeps a read-only sigilless term's state in its
slot. An element source
(`given @a[0]`, `given %h<k>`) binds the element's cell, as a `for` loop over an array does.
Until that is done, an element source is not slot-closed.

## 3. Consequences

- A slot-closed `Given` costs: one slot store, the `when_matched` save, and one opcode dispatch.
  No env write, so no overlay allocation in a light call frame. Each `$_` read is a `GetLocal`.
- The live by-name writeback (`topic_source_var` tests in the assignment, subst, smartmatch and
  `.=` handlers) is dead for slot-closed bodies. Once every topicalizer is slot-closed, it is
  removed, which removes the dual mechanism behind #19585.
- One more local per topicalizer. Frames grow by one slot per nesting level, not per execution.
- A routine compiled before this change and a routine compiled after it can interoperate: the
  env `_` is still written wherever a by-name reader may exist.

## 4. Alternatives

- **A VM fast path that skips the env insert when the frame "looks simple".** Rejected: the
  question "does anything read `$_` by name" is about the body's code, which only the compiler
  sees. A run-time guess would be correct only under an incomplete analysis (AGENTS.md, *Gain and
  risk*).
- **One `$_` slot per routine instead of per topicalizer.** Simpler numbering, but every nested
  topicalizer must then save and restore it, which is today's cost moved into the slot. Rejected.
- **Keep the env insert and only resolve reads to a mirror slot.** Removes the read cost but not
  the overlay allocation, and keeps two copies of `$_` in sync. Rejected.

## 5. Resolved scope questions

- `when` / `default` stay by-name readers in the first slice: a body with `when` keeps the env
  insert. Compiling `when` to a slot read is a later step with its own tests.
- The light sigilless binder's `TopicValue` writeback (`write_back_light_sigilless_topics`, env
  `_`) is unchanged in the first slice; it applies only to bodies that keep the env insert.
