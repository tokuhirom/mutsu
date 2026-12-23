# A block hands out its own `$` variable even when it holds a list or an object

`my &f = -> $a { my $x = $a; $x }; my $r := f((1, 2)); $r = 'new'` died with
"Cannot assign to a readonly variable or a value". The last statement of a
block hands its caller the variable's container, but only did so for a plain
value such as a number: for a `List`, `Array`, `Hash` or an object the caller
got the value alone. It now gets the container in every case, as on Rakudo.
