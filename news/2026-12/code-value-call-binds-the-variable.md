# `$n.$method`, `$n.&(@code[0])` and `f((@a[0]))` hand over the variable

A call through a code value passed a copy where Rakudo passes the container (#24081). These now reach the
caller's variable or element:

- `$n.&($code)`, `$n.&(%d<a>)` and `$n.$code`, with a block, a Sub or a Method object, also for `is rw`,
  `is raw` and `\SELF:` invocants, and for the object of a multi method;
- `5 R[&f] $n`;
- a private method with a raw invocant (`$x!p`);
- an element in parentheses as an argument: `f((@a[0]))`, `$o.m((%h<a><b>))`.

A method literal keeps the invocant it declares: `method ($s is rw: …)`, `method ($s is copy: …)` and
`method (::T $s: …)` follow their traits and type captures, and `.signature` shows the name.
