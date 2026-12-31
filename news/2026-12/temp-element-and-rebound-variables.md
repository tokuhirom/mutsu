# `temp` saves the element container, and closures hand on what they bound

- `temp @a[0] = 9` and `let %h<a> = 9` save the container of the element, as Rakudo does. An array or a hash that gets other elements inside the block (`@a = 5, 6`, `@a.shift`, `%h<a>:delete`) keeps them: the old value was written back into whatever stood there.
- A variable that a closure binds (`my $f = { $q := $x }; $f()`) is handed on as the container it is bound to by `temp $q`, `*@p is raw`, `|c` and `my \r = $q`. A store into `$q` is checked against the type of `$x`.
- After `for ^2 { my $e := $k }`, a list with an outer `$e` (`($e, 2)`, `a => $e`, `\($e)`) holds that variable, not `$k`. `my $g := $e` binds that variable, too.
- `$e{1;2} = 7` in a closure or a sub makes one item of the undefined `$e`: `my @a = $e` has one element.
- `for $x, my $ { $_++ }` can write its anonymous item.
