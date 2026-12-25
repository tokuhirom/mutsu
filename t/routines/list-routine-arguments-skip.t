# `skip($n, +values)`, without `use Test`, whose own `skip` hides it.

my $list = (3, 1, 2);
my @tests =
    skip(1, $list).elems == 0           => 'a List in a variable is one value',
    skip(1, (3, 1, 2)).List eqv (1, 2)  => 'a bare List is the values',
    skip(1, (3, 1, 2), 9).List eqv (9,) => 'each of several arguments is a value',
    skip(1, (3, 1, 2).map({ $_ })).List eqv (1, 2) => 'a Seq is the values',
    do { my $s = (3, 1, 2).map({ $_ }); skip(1, $s).List eqv (1, 2) } => 'in a variable too',
    do { my $s = (1..*).map({ $_ }); skip(2, $s).head(2).List eqv (3, 4) } => 'and when it never ends';

say "1..{ @tests.elems }";
for @tests.kv -> $i, $test {
    say "{ $test.key ?? 'ok' !! 'not ok' } { $i + 1 } - $test.value()";
}
