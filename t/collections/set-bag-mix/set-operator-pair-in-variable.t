use Test;

# A Pair that a list item's variable holds weighs a set operator's element, as
# a literal Pair does.

plan 9;

my $p = :42foo;

is-deeply 1 (+) ($p,), (1 => 1, foo => 42).Bag, '(+)';
is-deeply (1, $p) (|) 2, set(1, 2, 'foo'), '(|)';
is-deeply ($p,) (^) 1, set(1, 'foo'), '(^)';
is-deeply ($p,) (&) ('foo',), set('foo'), '(&)';
is-deeply ($p,) (-) (1,), set('foo'), '(-)';
is-deeply ($p, 1) (.) (:2foo,), (foo => 84).Bag, '(.)';
ok (:1foo,) (<=) ($p, 1), '(<=)';
ok ($p, 1) (==) (1, 'foo'), '(==)';
my $zero = :0foo;
is-deeply ($zero, 1) (|) 2, set(1, 2), 'a zero weight leaves the element out';
