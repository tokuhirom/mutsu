# `.defined` on an attribute holding a type object or a closure is faster

`$!attr.defined`, `.DEFINITE` and `.WHICH` on an expression whose value is a type object, a
class instance or a code object (a closure kept in an attribute, the usual "build the
comparator once" pattern) ran the whole generic method-call path: about 9,000 to 16,000
instructions for one definedness check. They now take the method table's lane for receivers
with no built-in shape, as the same call on a variable already did. A user class that declares
its own `defined` still answers it.

`$!unset.defined` inside a method drops from about 18,000 to 9,000 instructions per call, and
`.defined` on a closure from about 16,000 to 3,900. Methods whose parameters are all plain
scalars also skip building the call's argument-source list, which their frame never reads.
On the Grid-graph application benchmark (40×40) the instruction count drops by 4.5%.
Part of #18267.
