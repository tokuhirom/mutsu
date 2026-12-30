# A slice of a Map stores in order

- `my $m := (a => $x).Map; $m<a b> = 1, 2` stores 1 in `$x` before it fails at the missing key `b`, as Rakudo does.
- `my %m is Map = %h` takes the elements of `%h` without building a list of Pairs first (about 25% fewer instructions for three entries).
