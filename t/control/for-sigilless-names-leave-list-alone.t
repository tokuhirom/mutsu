use Test;

# `for @t -> \c, \r` over a List binds each name to the value and writes
# nothing back: a second pass sees the same items.

plan 9;

sub twice(@t) {
    my @seen;
    for 1, 2 { for @t -> \c, \r { @seen.push: c.raku ~ r.raku } }
    @seen.join(' ')
}
is twice((7, Nil, 8, 1)), '7Nil 81 7Nil 81', 'a Nil item, then a value';
is twice((7, 1, 8, Nil, 9, 2)), '71 8Nil 92 71 8Nil 92', 'a value, a Nil item, a value';

sub kept(@t) { for @t -> \c, \r { }; @t.raku }
is kept((7, Nil, 8, 1)), '(7, Nil, 8, 1)', 'the list is as it was';

sub indexed(@t) {
    my @seen;
    for 1, 2 { for @t.kv -> \k, \v { @seen.push: k ~ v.raku } }
    @seen.join(' ')
}
is indexed((Nil, 5)), '0Nil 15 0Nil 15', '.kv of a list';

# Containers behind the names are written through.
my @a = 1, 2, 3, 4;
for 1, 2 { for @a -> \a, \b { b = a; a++ } }
is-deeply @a, [3, 2, 5, 4], 'elements of an array';

my @n = 1, Any, 3, 4;
my @before;
for 1, 2 { for @n -> \a, \b { @before.push: b; b = 5 } }
is-deeply @before, [Any, 4, 5, 5], 'each pass reads what the last one stored';

my ($p, $q) = 1, 2;
for 1, 2 { for ($p, $q) -> \a, \b { a++; b = a } }
is-deeply ($p, $q), (3, 3), 'variables in a list';

my @z = 1, 2;
for 1, 2 { for @z.kv -> \k, \v { v++ } }
is-deeply @z, [3, 4], '.kv of an array';

my %h = a => 1, b => 2;
for 1, 2 { for %h.kv -> \k, \v { v++ } }
is-deeply %h, {a => 3, b => 4}, '.kv of a hash';
