# Loop kernels keep short-lived objects in registers

A native loop kernel now handles a loop body that constructs an object with
named arguments and only reads it through accessors or small numeric methods,
such as `for ^$n { my $p2 = Point.new(x => $_, y => $_ * 2); $sum +=
$p1.distance-to($p2) }` (ADR-22416 stage E2). The object is never allocated
while the loop runs: each attribute lives in a machine register, and the
inlined method reads it from there. When the loop finishes, the last
iteration's object is built once, so the variable holds what the ordinary
path would have left.

This applies only when nothing can tell the difference: the class's
construction runs no user code (no `BUILD`, `TWEAK` or custom `bless`), no
class declares a `DESTROY`, and the object never escapes (any other use, such
as storing it, passing it to a sub or printing it, keeps the ordinary path).

The `method-call` benchmark's loop went from about 6,600 to about 550
instructions per iteration. What remains is reading the attributes of the
object created before the loop.
