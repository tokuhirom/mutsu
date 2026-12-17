# ADR-22539: Loop kernels inline methods that construct an object, and calls on the result

- **Status**: Accepted (2026-12-17, tokuhirom)
- **Deciders**: tokuhirom, Claude
- **Issue**: [#22539](https://github.com/tokuhirom/mutsu/issues/22539)
- **Related**:
  - [ADR-22416](22416-loop-kernels-scalar-replace-non-escaping-objects.md): virtual objects (D2),
    their closed list of uses (D3), inlined leaf method calls (D4), guards (D5) and bail (D6).
    Its D7 lists "inlining non-leaf methods" as not decided. This ADR decides one such shape:
    a method whose kernel ends in a construction.
  - [ADR-19537](19537-jit-specialized-method-calls-and-construction.md): S5, the method kernel's
    construction (`KOp::New`, `vm_method_kernel_ctor`), whose site memo this ADR reuses.
  - [ADR-22513](22513-loop-kernels-carry-str-value-lanes.md): `Str` lanes. A temporary's `Str`
    attributes are left out here (§D7).
  - [ADR-19288](19288-native-int-num-kernels.md): loop kernels, the closed op list, bail and
    rerun.

## 1. Context

### 1.1 The gap

Raku++'s `objects` kernels are the widest gap mutsu has against rakupp 5.12. The rakupp-suite
bench row of 2026-12-17 has `objects-steady` at 1.41 s for mutsu, 1.57 s for rakudo and 0.066 s
for rakupp (21.5x rakupp, 31x in a later run), and `objects` at 10.7x. The body is:

```raku
class Point {
    has $.x; has $.y;
    method len2()     { $.x * $.x + $.y * $.y }
    method shift($d)  { Point.new(x => $.x + $d, y => $.y - $d) }
}
my $acc = 0;
for 1 .. 1_000_000 -> $i {
    my $p = Point.new(x => $i % 100, y => $i % 37);
    $acc += $p.shift(1).len2;
}
```

rakupp removes the allocations with escape analysis. mutsu builds two objects per iteration
and makes two full method calls: ~12,800 Ir per iteration (callgrind slope, profiling build,
main a87a0438c). No loop kernel enters (`loop-kernel: compiles=0`).

### 1.2 What ADR-22416 already covers, and what it does not

ADR-22416 E2 scalar-replaces `my $p = Point.new(...)`. Replacing the call with `$acc += $p.len2`
makes the same loop enter a kernel. Two shapes still decline the region:

1. **`$p.shift(1)` constructs an object.** Its method kernel (ADR-19537 S5) ends in `KOp::New`.
   ADR-22416 D4 inlines only kernels on the numeric lane, which return an `Int` or a `Num`.
2. **`.len2` is called on a stack value.** It is a `CallMethod` whose receiver is the previous
   call's result, not a local. ADR-22416 D3 admits a virtual object only through a `GetLocal`
   of its declared slot.

Storing the result first (`my $q = $p.shift(1); $acc += $q.len2`) declines as well, for the
first reason.

### 1.3 Why the loop kernel again

The loop kernel already has what this needs: the closed lists, the entry and poll guards (D5),
a rerun of a bailed iteration on the generic path (D6), and virtual objects as lanes. A
constructed temporary that lives only between two ops of one iteration is the simplest object
there is to replace. It is never stored, never seen at a bail and never seen at the exit, so it
needs no materialization and no layout.

## 2. Decision

### D1. An inlined constructing method

A method call whose receiver is a virtual object (D3) is also inlined when the site IC's method
kernel for the receiver's class ends in `KOp::New(c, n)` and, at kernel compile time, all of
these hold:

- the ops before the `New` are on the numeric lane's list (`numeric_ops`), with the same
  accessor rules as D4 of ADR-22416, plus `Param(i)` of a positional argument that types as
  `Int` or `Num` (D3). They compute the `n` named arguments;
- the construction is current: the method body's `GetBareWord` memo answers `c`
  (`push_bare_word_memo_hit`), and the body's construction site has a `CtorKvSiteMemo` entry for
  `c`, these keys, the registry write generation and the spec gate epoch, with `direct` set and
  `lazy_ok` (as the method kernel itself requires, `vm_method_kernel_ctor`);
- no class declares a `DESTROY` (as ADR-22416 D2);
- every argument of the construction types as `Int` or `Num`.

The inlined program computes the arguments. Its result is a **virtual temporary**: one lane per
attribute the direct construction stores, in the memo's `direct` order, holding the argument's
word. No object is built and no call is made.

### D2. The virtual temporary's closed list of uses

A virtual temporary is a typing-pass value (`K::VTemp`), never a slot. Exactly one op may
consume it, and that op must be the next one that takes a value from the stack:

| use | lowering |
|---|---|
| receiver of an inlined call (ADR-22416 D4, or D1 here) on a virtual receiver (D3) | its lanes, as `self` |
| receiver of a generated accessor (`.x`) | the lane |

Any other consumer escapes the value and declines the whole region: a store (including
`my $q = ...`, see D7), an argument, `return`, `say`, `===`, `.WHAT`, a sink, or a jump that
carries it to a join. A temporary therefore never lives across an iteration boundary, a poll, a
bail point after its last use, or the loop's exit. That is why it needs neither a layout nor a
materialization path.

### D3. Calls on a virtual receiver, with arguments from the stack

ADR-22416 D4 inlines only the borrowed call shape: every operand a `GetLocal` of an object slot.
`$p.shift(1)` has an `Int` argument and `.len2` has a stack receiver, so neither is that shape.
This ADR admits a plain `CallMethod` / `CallMethodMut` (no modifier, no named arguments, no
slip) when its receiver types as a virtual object:

- a `GetLocal` of an E2 virtual slot (ADR-22416 D2), read only as such a receiver. The typing
  pass gives the read a kind (`K::VirtRef`) that only the call consumes, so any other use still
  declines as before; or
- a virtual temporary (D1, D2).

Its positional arguments are the values above the receiver on the stack, each typed as `Int` or
`Num` by the region. The call is resolved like a borrowed shape: by the call site's IC entry for
the receiver's class, with the same admission rules (D4 of ADR-22416, or D1 here). The
program's reads of `self`'s attributes (`Attr`, a `SelfMethod` resolved to a generated
accessor) read the receiver's lanes. A `Param(i)` reads the `i`th argument's value. The kinds
come from the lanes' and arguments' types, not from a sample object, so a temporary needs no
instance to resolve against.

A chain (`$p.shift(1).shift(2).len2`) composes: each constructing call consumes one temporary
and produces the next.

### D4. Guards

There are no new guard kinds. ADR-22416 D5's entry and poll guard (method generation, registry
write generation, spec gate epoch) covers every resolution above. The construction memo and
the `GetBareWord` memo are both keyed by the write generation and the spec epoch. Adding a
`DESTROY` method bumps the method generation. An entry asks every condition of D1 again. A
poll re-checks the guard, so a change made while the kernel runs is not possible: no user code
runs inside a kernel.

### D5. Bail and rerun

A temporary is iteration-local, so a bail drops it with the iteration's other lanes
(ADR-22416 D6). The generic rerun constructs the real objects from the iteration's start. The
number of objects built is unobservable: there is no `DESTROY`, and the temporary never escaped.
The constructor runs no user code (`lazy_ok`), so the rerun repeats no side effect. An `Int`
overflow while computing an argument bails before anything is stored, as any kernel arithmetic
does.

### D6. Kill switch and tests

`MUTSU_KERNEL=off` turns every loop kernel off, as before. The stage's PR carries a differential
fixture run three ways (kernels on, `MUTSU_KERNEL=off`, `MUTSU_JIT=off`), comparing the results
with rakudo's. It covers:

- `objects`' loop;
- a chain of two constructing calls;
- a temporary whose class gains a `DESTROY` before the loop (declines);
- an `augment` or a mixed-in role that changes a method between entries (re-resolves or
  declines);
- a `BUILD` / `TWEAK` class (not `lazy_ok`, declines);
- an argument that overflows `Int` mid-run (a bail);
- each escaping use in D2 (declines).

### D7. Not decided here

- A temporary stored into a body-local `my $q` (ADR-22416 §8's open question). It is the same
  as an E2 virtual declaration whose layout comes from the construction memo rather than from
  the slot's previous object. It is left for a later amendment, after O1 is measured.
- `Str`, object or aggregate attributes in a temporary, and constructing methods whose
  arguments are not all `Int`/`Num`.
- Constructions outside loop kernels (the bytecode JIT, sub kernels).

## 3. Cost and benefit

The gain is the whole `objects` iteration. That is ~12,800 Ir today, against the few dozen
instructions the arithmetic needs: E2 brought the comparable `method-call` loop from ~6,600 to
~545 Ir, and here every read is of a lane rather than a carried object. The target is the
issue's close condition, `objects-steady` ≤ 2x rakupp, which is ~130 ns per iteration.

The cost is one more shape that can miscompile silently if the closed list misses an escape. It
is bounded the way ADR-22416 bounds it: an unlisted consumer declines, the guards are the
existing ones, and the differential fixture covers each consumer in D2.

## 4. Stages

| stage | content | target |
|---|---|---|
| O1 | D1-D5: constructing methods inlined, virtual temporaries, calls on a virtual receiver with stack arguments; the D6 fixture | `objects` loop enters a kernel; ≤ 300 Ir per iteration |

Close: `objects-steady+jit` ≤ 2x rakupp on the rakupp-suite bench CI median.

## 5. Alternatives considered

- **A general escape analysis over bytecode, outside loop kernels.** It would cover more shapes,
  but it needs its own deoptimization story. The loop kernel already has the closed lists, the
  guards and the rerun.
- **Making each allocation and call cheaper (ADR-19537 S5, ADR-19510).** Already done for this
  loop: 24.2k to 12.8k Ir. A further 10x needs the allocations gone, not cheaper.
- **Admit `my $q = $p.shift(1)` first (D7).** It reaches the same loop only after a rewrite by
  the user. The stack temporary is the shape the benchmark and idiomatic code use.

## 6. Risks

- A missed escape in D2 gives a wrong answer with no error. Mitigation: D2 is a closed list,
  checked by the typing pass on the abstract stack, and the differential fixture runs every
  escaping consumer.
- Nested inlining grows the kernel's code. The inlined program's op bound
  (`MAX_KERNEL_OPS`) applies per method, and a region already has a fixed bound on inlined
  sites.

## 7. Open questions

- Whether O1's measurement leaves a gap that only D7's stored temporaries close.
