# Captures, Proxies and array views reach the element they stand for

`.head(n)`, `.skip(n)` and `.iterator` of an Array read the Array when they are
read, as `.values` did already: after `my $s = @a.head(5); @a.push(3)`, `$s` has
the 3. A loop over `@a.head(9)` sees what its body adds.

`max`, `min`, `cmp`, `before`, `after`, `...`, `xx`, `but`, `coll`, `unicmp` and
the set operators read the value of a `Proxy` operand. `%h<a> max 7` answered
the smaller number when `%h<a>` was bound to a `Proxy` that holds 5.
`@a[0]++` on such an element, which threw, stores through the `Proxy`.

A store through a Capture reaches the variables: `c[0, 1] = 5, 6`,
`$c<a b> = 5, 6` and `$c[*] = 7, 8` were lost. `\($x)[0] = 3` on a read-only
parameter is refused; it used to change the parameter.

An element of a `BagHash`, `SetHash` or `MixHash` in a Pair (`a => $bag<a>`), a
named argument or a Capture writes the weight.
