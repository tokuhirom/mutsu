# ADR-19875: A when-free `given`/`with` body runs in the enclosing range

- **Status**: Accepted (2026-12-02, by the maintainer)
- Date: 2026-12-02
- Issue: [#19875](https://github.com/tokuhirom/mutsu/issues/19875); found on
  [#8673](https://github.com/tokuhirom/mutsu/issues/8673) (JSON::Fast encode)
- Relates to: [ADR-19613](19613-given-topic-in-a-frame-slot.md) (a `given` topic in a frame slot)

## Decision question

Should `given`/`with` with a slot topic (ADR-19613) and a body with no `when`, `default`,
`succeed` or `proceed` compile to **enter/leave ops around an inline body**, with its saved
topic state on a scope stack that error unwinding truncates? Today it is one compound op that
runs the body in a nested range and restores in Rust.

| | Flattened (proposed) | Compound op (today) |
| --- | --- | --- |
| Per execution | Two straight-line ops | Nested `run_range`: poll, a JIT range-entry attempt, a stack base, Rust-side save/restore (~600 Ir measured) |
| JIT | The body is part of the routine's range | The Tier A range scan rejects `Given`, so the whole routine stays interpreted |
| Unwinding | A die, `return` or `last` out of the body restores through the scope stack | Rust restores on every `Err` path of the op |
| Risk | A new unwinding responsibility, at the places that catch an `Err` | None new |

## 1. Context

`OpCode::Given` pops the topic and binds it, here into a frame slot. It saves
`topic_source_var`, `topic_container_source`, the when-matched flag and, under the reflective
latches, the env `$_` mirror. It runs `ip+1 .. body_end` through `run_range`, catches a succeed,
and restores everything on every exit, `Err` included. `BlockLocalScope`, `LetBlock` and the
dynamic-scope ops have the same shape.

For a body that can never `succeed`, the nested run buys nothing but the restore-on-error.

JSON::Fast wraps every `jsonify` call in `with obj { … }`. Per encode workload the op and its
nested run cost ~2.1M Ir, ~0.9%. Because the range scan does not admit `Given`, it also keeps
`jsonify` out of the JIT.

### How rakudo does it

`given EXPR BLOCK` is a call of the block with the topic as its `$_` parameter. When the block
needs no frame of its own, which is the case for a when-free body, the static optimizer
**inlines** it. The block's `$_` becomes a local of the enclosing frame, and there is no
call and no runtime save/restore.

`succeed` / `when` are control exceptions caught by a handler the `given` installs. A die or
`return` unwinds through MoarVM's frame and handler tables. The inlined `$_` is just another
local of the frame, so unwinding has nothing to restore for it. Only dynamic variables (`temp`,
`let`) have explicit restore records.

## 2. Decision (proposed)

### D1. Which `given` flattens

A `given`/`with`/`without` flattens when all of these hold:

- its topic is an ADR-19613 slot;
- it is not a statement modifier with a pointy or `is copy` binding;
- its body, outside nested routines and closures, contains no `when`, `default`, `succeed` or
  `proceed`;
- it opens no `BlockLocalScope` / `LetBlock` of its own.

Everything else keeps the compound op.

### D2. Enter and leave

`GivenEnter { slot, topic_readonly, … }` does `Given`'s entry half:
- binds the topic into the slot;
- pushes the saved fields (topic sources, when-matched, the mirror's previous `$_`) onto a
  **topic scope stack** in `TopicState`, a subsystem (ADR-10779), not a new `Interpreter`
  field.

The body follows inline. `GivenLeave { slot }` pops the record, restores the fields, clears the
slot and leaves the body's value, or `Nil`, exactly as `Given` pushes it.

### D3. Unwinding restores through the scope stack

Every place that catches an `Err` and continues running code restores the topic scope records
pushed since it began, newest first: the try/CATCH region ops, a loop's `next`/`last` catcher,
and a routine frame's exit. Each of them records the stack depth when it starts.

A routine frame's exit truncates to its entry depth. That covers a `return` or a die out of a
flattened body, and a `last`/`next` that leaves a flattened body inside a loop.

The slot itself needs no restore. Like rakudo's inlined `$_`, it is a local of the frame.

## 3. Consequences

- A when-free `given`/`with` costs two straight-line ops. The routine around it becomes
  JIT-able. The JIT admits the two ops as straight-line steps, and its bail path already re-runs
  the iteration on the interpreter.
- One new invariant: **an `Err` catcher truncates the topic scope stack to its entry depth.**
  A catcher that forgets leaves stale saved fields, which a later `GivenLeave` of an enclosing
  flattened `given` would restore. The catchers are few and fixed (try/CATCH, loop control,
  frame exit), and a debug assertion at frame exit (stack depth equals entry depth) catches a
  missed one in the test suite.
- `BlockLocalScope`, `LetBlock` and the dynamic-scope ops keep the compound form. This ADR does
  not change them, but the scope stack could take them later.

## 4. Alternatives considered

- **Keep the compound op and trim the nested run** (skip the JIT range attempt and the poll):
  ~0.27% on encode, and `jsonify` still cannot be JIT'd.
- **Flatten every `given`, `when` bodies included**: `succeed` would need a jump target and a
  handler record, which is rakudo's handler machinery. More than the when-free case needs.

## 5. Open questions

- Whether the frame-exit truncation should live in the routine-stack push/pop (one place),
  or in each call path's exit.
- Whether `BlockLocalScope` should follow in the same ADR, since it has the same unwinding
  shape.

## 6. Implementation

The compiler emits `GivenEnter` and `GivenLeave` for a slot-closed body when
the `given`/`with` itself needs neither a block-local save, a `let`/`temp`
frame, nor a phaser or implicit exception wrapper. The same pair covers the
value-position form. Other bodies retain `Given` or `DoGivenExpr`.

The VM records the entry stack height, topic source fields, matched flag and
optional reflective env mirror in `TopicState::inline_given_scopes`. A normal
`GivenLeave` restores one record and turns the body's stack tail into its
single result. Each `run_range` entry records the scope depth and restores
records opened inside that range when an error or control signal leaves it.
That single range boundary covers the try/CATCH and loop catchers as well as
the range's own exit. The VM's several routine call paths snapshot the depth
at frame entry and restore before releasing the frame's local slots. The
top-level and re-entrant execution loops do the same. A nested catcher keeps
records that were active when its own range started.

Suspension is not an exception exit. A gather's `take` and a parkable task's
`await` preserve the inline scope records with their coroutine or parked frame,
then restore them alongside locals and the operand stack on resume. The range
unwinder leaves these two signals alone; the enclosing frame still removes its
live copy before returning to its caller. The saved record type lives in the
value layer so a lazy list can own it without depending on the VM.
