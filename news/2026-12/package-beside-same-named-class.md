# A package's sub is called, not that of an earlier class of its name

After `{ my class P { our sub get { ... } } }`, a `my package P` or `my module
P` in another block (or another `EVAL`) had its `P::get()` answered by the
sub of the earlier class, which reads and writes the earlier block's
variables. The call now goes to the package in scope
([#24383](https://github.com/tokuhirom/mutsu/issues/24383), a regression since
v2.0.0).
