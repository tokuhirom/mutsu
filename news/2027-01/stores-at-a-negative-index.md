# A store at a computed negative index dies

`my $i = -1; %h<a>[$i] = 9` stored nothing and said nothing, and `my $a; $a[$i] = 5` made a hash with the
key `-1`. Both die with `X::OutOfRange` now, as do rows, deeper chains, attributes, `temp` and `let`.

`@a[sub { 1 }] += 4`, `temp @a[sub { 0 }] = 9` and the other stores that read the element as well call a `sub`
without a signature with no argument again. They failed with "Too many positionals passed".
