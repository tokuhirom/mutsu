use v6;
use Test;

# `$obj{KEY}` calls the object's own AT-KEY whatever kind of value KEY is.
plan 29;

class P { method AT-KEY(\k) { "got {k.raku}" } }
my $p = P.new;

is $p{True},           'got Bool::True', 'a Bool';
is $p{Nil},            'got Nil', 'Nil';
is $p{1i},             'got <0+1i>', 'a Complex';
is $p{2.5},            'got 2.5', 'a Rat';
is $p{10 ** 30},       'got 1' ~ '0' x 30, 'a big Int';
is $p{v1.2},           'got v1.2', 'a Version';
is $p{set(1)},         'got Set.new(1)', 'a Set';
is $p{$(1, 2)},        'got $(1, 2)', 'an itemized list';
is $p{$[1, 2]},        'got $[1, 2]', 'an itemized array';
is $p{$%(a => 1)},     'got ${:a(1)}', 'an itemized hash';
is-deeply $p{1..2},    ('got 1', 'got 2'), 'a range is a slice';
is-deeply $p{1, True}, ('got 1', 'got Bool::True'), 'a list is a slice';
is-deeply $p{(1, (2, 3))}, ('got 1', 'got (2, 3)'), 'a list among the keys is one key';
is-deeply $p{()},      (), 'no key';

role R { method AT-KEY(\k) { "got {k.raku}" } }
my $mixed = { a => 1 } but R;
is $mixed{True}, 'got Bool::True', 'the AT-KEY of a role mixed into a hash';
is-deeply $mixed{1..2}, ('got 1', 'got 2'), '... with a range';
is (5 but R){Nil}, 'got Nil', '... of a role mixed into a number';

class Dies { method AT-KEY(\k) { die "no {k.raku}" } }
throws-like { Dies.new<a b> }, X::AdHoc, message => 'no "a"', 'an exception in a slice gets out';
throws-like { Dies.new{1, 2.5} }, X::AdHoc, message => 'no 1', '... whatever the keys';
throws-like { ({ a => 1 } but role { method AT-KEY(\k) { die 'x' } }){Any} },
    X::AdHoc, message => 'x', '... and of a mixed-in role';

class Q { }
for True, Nil, 2.5 -> \key {
    throws-like { Q.new{key}.sink }, Exception, message => /'Q does not support associative'/,
        "no associative subscript: {key.raku}";
}
throws-like { say Q.new{1, 2} }, Exception, message => /'Q does not support associative'/, '... of a slice';

class Row { method AT-POS(\k) { "at {k.raku}" } }
is-deeply Row.new[1, 2.5, (3, 4)], ('at 1', 'at 2', ('at 3', 'at 4')), 'the slice of an own AT-POS';

class H is Hash { }
my $h = H.new;
$h{1..2} = 5, 6;
is-deeply $h{1..2}, (5, 6), 'a range of keys of an is Hash instance';
is-deeply bag(<a a b>){'a'..'c'}, (2, 1, 0), 'a range of keys of a Bag';
is-deeply set(<a b>){'a'..'c'}, (True, True, False), '... of a Set';
is-deeply (a => 1.5).Mix{'a'..'b'}, (1.5, 0), '... of a Mix';
