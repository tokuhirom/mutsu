# ADR-22521: Loop kernels hold a small `Rat` as two machine words

- **Status**: Accepted (maintainer (via project chat, 2026-12-17); recorded in [#22522](https://github.com/tokuhirom/mutsu/pull/22522#issuecomment-7805183418); proposed 2026-12-17)
- Date: 2026-12-17
- Issue: [#22521](https://github.com/tokuhirom/mutsu/issues/22521)
- Extends: [ADR-19288](19288-native-int-num-kernels.md) (native `Int`/`Num` loop kernels and their
  per-iteration rerun), [ADR-22416](22416-loop-kernels-scalar-replace-non-escaping-objects.md)
  (multi-word lanes in a loop kernel, the bail invariant of its D6)
- Related: [ADR-0117](0117-str-methods-and-nqp-ops-share-one-routine.md) (one implementation per
  primitive)

## Decision question

Should a loop kernel admit a slot that holds a plain `Rat` whose parts fit an `i64`, kept as a
numerator word and a denominator word, so that a loop over decimal literals (`0.01 * $x`,
`$t += $r`) runs natively as the same loop over `Int`s already does?

| | Rat lanes (proposed) | Today |
| --- | --- | --- |
| `my $r = 0.01 * $i; $t += $r` | two words per `Rat`, a reduce helper per op, no allocation | generic ops, one `Rat` allocated and dropped per op |
| overflow past `i64` | bail, rerun the iteration in the interpreter | the interpreter's `BigRat`/`Num`/`$*RAT-OVERFLOW` path |
| per iteration (`rats`) | ~100-200 Ir expected | ~5,000 Ir |

## 1. Context

Raku++'s `rats` kernel:

```raku
my $t = 0; my $d = 0;
for 1 .. 200_000 {
    my $r = 0.01 * ($_ % 97);
    $t += $r;
    $d += $r.denominator;
}
```

mutsu takes about 92 ms, rakupp 5.12 about 35 ms, rakudo about 450 ms (4-core container, wall
clock). The same loop with `1 *` in place of `0.01 *` takes **10 ms** on mutsu, because it becomes
a native loop kernel. The typing pass (`vm_loop_kernel_typing`) knows only `Int` and `Num` values,
so the first `Rat` constant declines the loop.

The generic iteration costs about 5,000 instructions (callgrind, release build, 50k iterations):

- the stores of `$r`, `$t` and `$d`: `set_local_lean`, the metadata lanes and the read-only
  clear, about 650;
- the `my $r` declaration: `SetVarDynamic`, `env_free_slot`, `rebind_sym`, about 680;
- the `Rat` arithmetic: `plain_rat_small` 350 and the `Add`/`Mul`/`Mod` handlers 400. On top of
  that, the value boxing (`payload_op`, `from_repr`, drop, malloc/free) costs about 480;
- `GetLocal` of refcounted values, about 350;
- `.denominator` through the JIT site arm, about 280.

None of these is a single lever. ADR-22434 tried to make the stores cheaper and was dropped at
about 4%. Like the `Str` slots of ADR-19681 and the objects of ADR-22416, the fix is a loop that
does not go through the layers at all.

## 2. Decision (proposed)

### D1. The slot kind

A new `SlotKind::Rat` holds a `Rat` as two `i64` words, the numerator and the denominator, in
lowest terms with a positive denominator. That is the invariant `make_rat` keeps for every
plain `Rat`.

A carried slot is admitted as `Rat` when at kernel entry it holds a plain `Rat`, meaning
`Value::as_rat_parts` answers. That rules out `FatRat`, a `Rat` subclass, a mixin, an allomorph,
a container and a zero denominator (`<1/0>`). The existing carried-slot rules also apply: the
slot is untyped, not captured and so on. A slot whose kind at entry is `Int` stays `Int`, and
a store of a `Rat` into it declines the kernel, as a `Num` store into an `Int` slot does today.
An accumulator that starts as `my $t = 0` is therefore an `Int` at the first attempt. ADR-19288
D5's driver tries again after 256 iterations, and by then `$t` holds a `Rat`, so the second
attempt admits it. The kernel never has to change a slot's kind partway through, and the value
written back is the one the generic path would have left (`Int` stays `Int`).

A slot declared in the body (`my $r = <Rat expr>`) takes the kind of its initializer, as an
`Int` declaration does.

### D2. The closed list of `Rat` uses

The typing pass gets a value kind `K::Rat`, which lowers to two Cranelift variables. It
produces `K::Rat` from:

- a `Rat` constant (`LoadConst` of a plain `Rat`);
- a read of a `Rat` slot;
- `+`, `-` and `*` of two values that are each `Rat` or `Int`, with at least one `Rat`;
- unary `-` of a `Rat`.

It consumes `K::Rat` in:

- a store into a `Rat` slot (`SetLocal`, `SetLocalDecl` and the `+=`/`-=`/`*=` forms);
- `.numerator` and `.denominator`, which give `K::Int` with no call;
- `==`, `!=`, `<`, `<=`, `>` and `>=` against `Rat` or `Int`, which cross-multiply in `i128`
  and give `K::Bool`.

Anything else declines the loop at compile time. That includes `/` and `div`, `%`, `**`,
mixing with `Num`, `.Num`, `.Str`, interpolation, passing a `Rat` to a call and storing it into
an element.

### D3. One implementation of the arithmetic

`+`, `-` and `*` call one helper, `kernel_rat_op(op, an, ad, bn, bd, out)`. It calls the same
`reduced_rat_op` that `plain_rat_small` uses, so the kernel and the interpreter cannot disagree
on a result (ADR-0117). When the helper declines (an `i64` overflow in a product or in the
reduced parts), the kernel **bails**: the iteration reruns in the interpreter, which takes the
`BigRat`/`Num` path and consults `$*RAT-OVERFLOW` exactly as today. A `Rat` result that would
leave `i64` is therefore never produced natively.

The helper is a plain `extern "C"` call that writes the two words to a context buffer.
Inlining the gcd in Cranelift is left to later measurements.

### D4. Bail, exit and writeback

This adds no effect to ADR-22416 D6's list. A `Rat` op is pure and allocates nothing the program
can see. A bail writes back the slots' values from the start of the iteration, as for `Int`.

At exit and at a bail, a `Rat` slot is written back as `make_rat(n, d)`. That is one allocation
per kernel exit, never per iteration. The frame afterwards holds a plain `Rat` equal to the one
the generic path would have left. Its identity differs, but nothing saw the intermediate values
(D2 lets no `Rat` escape the kernel).

### D5. Kill switch and tests

`MUTSU_KERNEL=off` already turns every loop kernel off. A new `MUTSU_KERNEL_RAT=off` declines only
`K::Rat`, so a `Rat` miscompile can be isolated without losing the other kernels.

The tests run every case with the kernel on and off, and both runs must agree:

- `+`, `-`, `*` and comparisons over mixed `Int`/`Rat` operands;
- negative values, a numerator or denominator at `i64::MAX`, and a product that overflows
  partway through a loop, which must bail and continue as `BigRat` or `Num` under each
  `$*RAT-OVERFLOW` setting;
- a slot that holds an `Int` at entry and a `Rat` later (declined);
- `FatRat` and `Rat` subclasses (declined);
- the `.numerator`/`.denominator` reads.

## 3. Cost and benefit

The gain is about 4,800 instructions per iteration of a loop over small `Rat`s. `rats` should go
from ~92 ms to roughly the `Int` form's 10-20 ms, below rakupp. Money and unit loops in user code
use the same shape, since every decimal literal in Raku is a `Rat`.

The cost is a second kind of multi-word lane in the typing pass and the emitter, about 400-600
lines. The risk is a silent miscompile: a wrong result with no error. Three things bound it. The
arithmetic is the same function the interpreter calls (D3). Overflow never runs natively. The
use list is closed (D2). The `MUTSU_KERNEL=off` differential tests check the rest.

There is no new deopt, no frame-state map and no change outside loop kernels.

## 4. Alternatives considered

- **Keep the generic path and trim it**: cheaper stores (ADR-22434, dropped at about 4%), an
  unboxed small-`Rat` `Value` that needs no allocation, a faster declaration. Each one saves
  10-15%, and together they still leave the loop near 3k instructions per iteration.
- **A `Rat` as an `f64` in the kernel**: wrong. A `Rat` is exact, and `0.1 + 0.2 == 0.3` must
  hold.
- **`i128` parts**: fewer bails, but a mismatch with the interpreter, whose small `Rat` is `i64`.
  A result between `i64` and `i128` would be a `Rat` natively and a `BigRat` in the
  interpreter.

## 5. Stages

- **R1**: `K::Rat`, `SlotKind::Rat`, D2's arithmetic and stores, D3's helper and bail, D4's
  writeback, the kill switch and the differential tests. `rats` should land here.
- **R2** (only if R1's numbers ask for it): comparisons and `.numerator`, if they are not in R1,
  plus an inlined gcd.

## 6. Open questions

- Whether `/` by an `Int` constant should be admitted (`$x / 100`). It is common in money code,
  but it is the one operation that can make a zero denominator, so it is left out of R1.
