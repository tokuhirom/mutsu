# Loop kernels inline method calls on objects made before the loop

A native loop kernel now handles a loop whose body reads an accessor of an
object created before the loop, or calls a small numeric method on it, such as
`for ^$n { $s += $p.dist($q) }` (ADR-22416 stage E1). At loop entry the kernel
resolves each such call the way the call itself would, and computes it inline
over machine integers and floats: a generated accessor becomes one attribute
read, and a method whose body is a numeric method kernel becomes that kernel's
arithmetic. Every read still goes to the live object and re-checks the method
table generations, so an attribute written, a method wrapped or a role mixed
in part way through the loop is seen at the next iteration, which then runs on
the ordinary path. An `Int` overflow leaves the kernel for a big integer as
before.

For `$s += $p.dist($q)` (two accessor reads, two attribute reads, `** 2` and
`.sqrt`) an iteration went from about 2,900 to about 1,030 instructions, and
`$s += $p.x + $p.y` from about 2,800 to about 520.
