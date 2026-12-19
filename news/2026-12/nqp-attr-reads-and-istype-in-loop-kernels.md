# Loop kernels read `nqp::getattr_i`/`_n` and answer `nqp::istype`

A loop that only reads an object now stays in a loop kernel when it reads that
object's native attributes with `nqp::getattr_i` / `nqp::getattr_n` or tests
it with `nqp::istype`. This is the shape nqp-heavy modules (the `::Fast`
family) use.

- **Attribute reads.** The read becomes one read of the attribute's layout
  slot, the same read an inlined accessor does. It re-checks the registry
  generations, the layout and the value's kind each time, and bails
  otherwise.
- **`istype`.** The answer is computed once at entry, since the object's
  class cannot change in the region. Each use re-checks the registry
  generations.
- **Objects bound with `:=`** (`my $c := nqp::create(C)`) are read through
  their immutable binding cell.
- **The compiler** now treats `nqp::getattr_i(...)` as a native `int` operand,
  so `nqp::add_i($s, nqp::getattr_i(...))` compiles to the machine add.

Per iteration (callgrind, release build), `nqp::getattr_i` went from 2,615 to
418 instructions and `nqp::istype` from 3,478 to 81. The empty loop is 14.
This is stage K1 of ADR-9291 Amendment 1.
