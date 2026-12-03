# nqp::push and .push bind the topic's container

`nqp::push`, `IterationBuffer.push` and `.unshift` already bound a named scalar's container (#17957, #17658). They now bind the topic's container too (#19997), so a later `$_ = v` shows through the buffer, as in rakudo:

```raku
use nqp;
my $k := IterationBuffer.new; $_ = 8; nqp::push($k, $_); $_ = 9;
say $k.List;   # (9), was (8)
```

The topic is not a local of the frame that pushes it. So the container capture fell back to the topic's value. It now promotes the topic's env entry to a shared cell, the way it already did for a dynamic variable. `nqp::push`'s operand compiles to that capture for `$_` too.

A loop's topic is still each element's own container: `for @a { nqp::push($k, $_) }` holds `@a`'s elements.
