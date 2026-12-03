# A block called from a `grep` callback keeps its own `$_`

A block called with an argument binds that argument as its `$_`. When such a
block ran inside a `grep` callback and stored `$_` into a container
(`nqp::push($buf, $_)`, `nqp::bindpos`), mutsu rebound the block's `$_` to the
`grep` loop's current element (#20044):

```raku
use nqp;
my $buf := nqp::create(IterationBuffer);
my $b = { nqp::push($buf, $_); say $_ };
(^1).grep({ $b("x"); True }).eager;   # rakudo and now mutsu: x (was 0)
```

The `grep` loop marks its topic as an alias of the element (the topic source),
so that a `$_` captured into a container names the element's own Scalar. That
mark stayed visible inside the called block, whose `$_` is its own argument.
A closure call that binds an argument now hides the caller's topic source
while it runs.

ParaSeq's hypered `grep` hit this: its resuming `:catch` pushes the exception
with `nqp::push($exceptions, $_)` and then calls `.resume` on `$_`, which had
become the element.
