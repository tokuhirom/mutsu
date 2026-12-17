# ADR-22515: A `given` with a `when`/`default` ladder runs as jumps

- **Status**: Accepted (maintainer (via project chat, 2026-12-17); recorded in [#22516](https://github.com/tokuhirom/mutsu/pull/22516#issuecomment-7801484685); proposed 2026-12-17)
- Date: 2026-12-17
- Issue: [#22515](https://github.com/tokuhirom/mutsu/issues/22515)
- Extends: [ADR-19875](19875-flatten-when-free-given-into-the-enclosing-range.md) (when-free
  `given` flattened into `GivenEnter`/`GivenLeave`), [ADR-19613](19613-given-topic-in-a-frame-slot.md)
  (a `given` topic in a frame slot)

## Decision question

Should a `given` whose body is a `when`/`default` ladder compile like ADR-19875's when-free
`given`, a `GivenEnter`/`GivenLeave` pair around an inline body, with each `when` turned into a
test and a forward jump to the `GivenLeave`? Today it is the compound `Given` op, a nested range
per matched `when` body, and a heap-allocated succeed signal that unwinds to the `Given`.

| | Jumps (proposed) | Compound ops (today) |
| --- | --- | --- |
| A matched `when` | Its body, then a `Jump` to the leave with the body's value | A nested `run_range` (poll, JIT range-entry attempt), then a `RuntimeError` succeed signal caught by `Given` |
| The topic | ADR-19613 slot | Bound by name in the env (`when` is not on the slot-closed allow-list) |
| JIT | The loop around it stays in the JIT, and a plain-Int ladder can reach the native loop kernel | The range scan rejects `Given`/`When`: the whole loop is interpreted |
| A `succeed` from a callee | Caught at the range boundary through the scope record (D4) | Caught by `Given`'s Rust `Err` arm |

## 1. Context

Raku++'s `mainwhen` kernel is a three-way `when 0` / `when 1` / `default` ladder over `$i % 3`
in a 200k-iteration loop. mutsu runs it in 100 ms, rakupp in about 15 ms, and rakudo in about
700 ms (CPU time). The same program written with `if`/`elsif` runs in **10 ms** on mutsu, because the loop
becomes a native kernel. The ladder is the only difference.

Per iteration (callgrind, release build) the ladder costs about 5.8k instructions:

- the `Given` op itself, about 870 (self);
- binding, reading and removing `$_` in the env, about 750 (`insert_sym`, `get_sym`,
  `remove_sym`, `rebind_sym`). The body is not slot-closed, because `when` is not on
  ADR-19613's allow-list;
- entering the matched `when` body as a range, about 500 (`run_range`, `try_enter_range`);
- the succeed signal, about 200: a `RuntimeError` allocated, given a container ref, matched and
  dropped;
- the match itself, about 300 after #22501.

### How rakudo does it

A `when` is `if $_ ~~ COND { BODY; succeed }`. `succeed` throws a control exception that the
`given`'s block handler catches. Rakudo's static optimizer inlines the `given` block, but the
throw stays a throw, which is why rakudo is slower than mutsu here. rakupp compiles the ladder
to plain branches. A `succeed` that reaches it from a callee still goes through rakupp's handler
path.

## 2. Decision (proposed)

### D1. Which `given` flattens

A `given` (not `with`/`without`, not a statement modifier) flattens when all of these hold:

- ADR-19875's conditions, with the "no `when`/`default`" one replaced by the next two;
- every `when` and `default` in the body sits directly at the body's statement level, not
  inside a nested block, `if`, loop or closure;
- the body, outside nested routines and closures, contains no `proceed` and no `succeed` of
  its own;
- each `when`'s condition and body pass ADR-19613's slot-closed scan. The `when` statement is
  added to the allow-list: its match reads the topic slot.

Everything else keeps `Given`. That includes a `when` nested in an inner block, a `proceed`, a
`for` body with `when` (whose topic is the loop's), and the statement-modifier forms.

### D2. The ladder lowers to tests and jumps

```
GivenEnter { slot, .., succeed_end: L }      ; D4: records L as the catch point
<cond 1>  WhenTest { slot, matcher_kind }    ; pushes Bool
JumpIfFalse(next1)
<body 1>  Jump(L)                            ; the body's value stays on the stack
next1: <cond 2> WhenTest ... JumpIfFalse(next2) <body 2> Jump(L)
next2: <default body>
L: GivenLeave { slot }
```

- `WhenTest` is `when_condition_matches` without the topic lookup. It smartmatches the slot's
  value against the condition and pushes a Bool. The `Int`-literal fast path of #22501 moves
  into it. A `Bool` condition is a plain `JumpIfFalse` on the condition, as `exec_when_op`
  treats it today.
- A matched body leaves its value as the clause value (ADR-0052 §2.1) and jumps to `L`.
  `GivenLeave` already turns the stack tail above its entry height into the `given`'s single
  value. Falling off the ladder (no clause matched, no `default`) reaches `L` with an empty
  tail, which gives `Nil`, as `Given` does today.
- The when-matched flag is set before the jump. It is saved and restored by the scope record
  as today, so an enclosing `for`'s `when`-ends-the-iteration logic sees the same flag.

### D3. JIT and the native kernel

`GivenEnter`, `GivenLeave` and `WhenTest` get JIT step shims, so the loop around a flattened
ladder stays compiled. The loop-kernel admission (ADR-22416) may later admit a `WhenTest` with
an `Int` literal on an `Int` slot as a native compare. This ADR does not require that. D2 alone
removes the nested ranges, the env traffic and the signal.

### D4. A `succeed` from a callee still lands on the `given`

`succeed` is dynamic in mutsu, as in rakudo (#10554, `t/control/succeed-propagates-through-calls.t`):
a routine called from a `when` body can `succeed` the caller's `given`. The flattened `given`
has no op left to catch it, so the scope record catches it instead:

- `GivenEnter` records `succeed_end = L` in its `TopicState::inline_given_scopes` record.
- ADR-19875 §6's range-boundary unwinder already restores the records opened inside a range when
  an `Err` leaves it. For a succeed signal, it checks the innermost record opened inside this
  range. If that record has a `succeed_end`, it truncates the operand stack to the record's
  entry height, pushes the signal's value, sets `ip = succeed_end` and resumes the range. It
  does not restore that record: `GivenLeave` at `L` does.
- A record without `succeed_end` (a when-free `given`) does not catch, as today.

A `proceed` is dynamic too: `sub p { proceed }` called from a `when` body moves on to the next
clause, on rakudo and on mutsu today (`given 1 { when Int { p() }; when 1 { "second" } }`
gives `second`). D1 only declines a `proceed` written in the body, so the flattened form must
also catch one from a callee:

- The compiler writes a clause table for each flattened ladder: for each `when` body, its ip
  range and the ip of the next clause's test (or `L` after the last one). `GivenEnter` names the
  table, and the record keeps it.
- When a proceed signal reaches the range boundary and the innermost record opened in this range
  has a table, the unwinder looks up the ip the `Err` left from, truncates the stack to the
  record's entry height, and resumes at that clause's next-test ip. An ip outside every body
  (a `proceed` from the topic expression or a condition) does not catch, which is what `Given`
  does today.
- The hot path pays nothing: the table is read only when a signal arrives.

This is the one new behaviour of the range loop: it can resume after a caught `Err`, at a
target fixed by the compiler. Today only try/CATCH region ops do that.

### D5. What declines, and the switch

The compiler keeps the compound `Given` for any `given` that has one of these, so their meaning
cannot change:

- a `when`/`default` that is not at the body's top level, for example inside a nested block, an
  `if`, a loop or a closure;
- `proceed`, or `succeed` written in the body itself;
- a `CATCH`/`CONTROL` phaser, or another phaser that needs a block leave, anywhere in the body.
  This is ADR-19875's `has_catch_or_control` and phaser exclusions. A `CONTROL` outside the
  `given` never saw a `when`'s succeed even before, because the innermost `given` catches it first;
- a pointy, `is copy`, element-source or `is rw`-tail topic, or a statement-modifier `given`;
- a body that is not slot-closed (ADR-19613);
- an enclosing `for` whose own `when` handling reads the flag. The flag is saved and restored as
  before (D2), so this case flattens.

`MUTSU_GIVEN_FLATTEN=off` makes the compiler emit `Given` for every ladder. The differential
test in §3 runs both settings.

## 3. Consequences

- `mainwhen` should land near the `if`/`elsif` form. The target is within 2x of rakupp; the
  issue's close condition is 30 ms or less on the bench box.
- A `given` ladder in a hot routine stops costing an env overlay per call. That is the same
  win ADR-19613 gave when-free bodies, now also for `when`.
- New invariant: a succeed signal caught at a range boundary resumes at a compiler-fixed ip with
  the stack at the record's entry height. The differential test runs the same ladders through
  the flattened form and through `Given`, the latter forced by a nested-block `when`, and must
  agree. It covers value position, statement position, a callee `succeed`, a callee `proceed`, a `die` out of a
  `when` body, `last`/`next` out of a ladder inside a loop, and a ladder inside a gather.
- `when` in a `for` body and `proceed` keep their current paths.

## 4. Alternatives considered

- **Trim the compound op**: skip the JIT range attempt for `when` bodies, pool the succeed
  signal, cache the `_` lookup. This saves about 30%. The loop still stays out of the JIT and
  the env traffic remains, so it is nowhere near the `if` form.
- **Desugar `when` to `if` in the parser**: wrong for a callee's `succeed` and for the
  when-matched flag, and it would change `.raku`/RakuAST output.
- **Flatten `with`/`without` ladders too**: their topic is the definedness-tested value, and the
  same lowering applies. Left for a follow-up once D1-D4 are in, to keep the first change
  testable.

## 5. Open questions

- Whether `default` should also accept being followed by statements. That code is unreachable
  in Raku, but the compiler accepts it today.
- Whether the JIT shim for `WhenTest` should inline the `Int`/`Str` literal compare, or leave
  that to D3's kernel admission.
