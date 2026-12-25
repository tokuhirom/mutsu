# `f(|@a)`: values for read-only parameters, and lazy lists

When an element of `@a` was bound to a variable (`@a[0] := $v`), `f(|@a)` gave a read-only parameter the
container, so a later change of `$v` changed the parameter. It now takes the value, for positional and
named parameters of subs, methods and blocks (#24082).

A lazy list that ends gives one argument for each element: `three(|@lazy)`, `[+] |(lazy 1, 2, 3)`. It was
passed as one item (#24083). The array is an ordinary array afterwards, as in Rakudo. A list that may not
end is still handed to a slurpy parameter as it is.
