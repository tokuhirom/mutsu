use Test;

# A multi whose winner the dispatch already checked binds it on the light call
# path whatever plain type its parameters name, and a literal candidate no
# longer keeps its family off that path (#22600). Every answer is rakudo's.

plan 30;

enum E <Foo Bar>;
class A { has $.v }
class B is A { }

# Built-in types with a smiley.
multi k(Array:D $a, Int:D $n)  { "array{$a.elems}-$n" }
multi k(Hash:D $a, Int:D $n)   { "hash{$a.elems}-$n" }
multi k(Date:D $a, Int:D $n)   { "date{$a.year}-$n" }
multi k(E:D $a, Int:D $n)      { "enum{$a.key}-$n" }
multi k(Callable:D $a, Int:D $n) { "code{$a($n)}-$n" }
multi k(Any:U $a, Int:D $n)    { "undef{$a.^name}-$n" }
my @a = 1, 2;
my %h = a => 1;
my @out;
for ^3 -> $i {
    @out.push: k($_, $i) for $(@a), $(%h), Date.new(2020, 1, 1), Foo, { $_ * 2 }, Str;
}
is @out[^6].join(' '),   'array2-0 hash1-0 date2020-0 enumFoo-0 code0-0 undefStr-0', 'first round';
is @out[6..11].join(' '),  'array2-1 hash1-1 date2020-1 enumFoo-1 code2-1 undefStr-1', 'second round';
is @out[12..17].join(' '), 'array2-2 hash1-2 date2020-2 enumFoo-2 code4-2 undefStr-2', 'third round';

# The container of an aggregate is the caller's.
multi grow(Array:D $a) { $a.push(9); $a.elems }
multi grow(Hash:D $h) { $h<z> = 1; $h.elems }
is (grow(@a), grow(@a), @a.elems).join(','), '3,4,4', 'an array is shared';
is (grow(%h), grow(%h), %h.elems).join(','), '2,2,2', 'a hash is shared';

# How a `$` parameter holds what it binds.
multi each(List:D $l, Int $n) { my $c = 0; $c++ for $l; $c }
multi each(Associative:D $l, Int $n) { my $c = 0; $c++ for $l; $c }
is each((1, 2, 3), 1), 1, 'a list bound to a scalar parameter is one item' for ^2;
is each({ a => 1, b => 2 }, 1), 2, 'a hash still iterates' for ^2;

# Assignment to an `is copy` parameter still checks its type.
multi cp(A:D $x is copy, Int:D $n) { $x = $n }
multi cp(Str:D $x is copy, Int:D $n) { $x = $n.Str; $x }
throws-like { cp(A.new, 1) }, X::TypeCheck::Assignment, 'a copy keeps its type' for ^2;
is cp('q', 7), '7', 'and takes a value of it' for ^2;

# Nameless parameters.
class Other { }
multi nl(A:U, Int $n) { "A$n" }
multi nl(Other:U, Int $n) { "O$n" }
multi nl(A:D, Int $n) { "a$n" }
is (nl($_, 1) for A, B, Other, A.new, A).join(' '), 'A1 A1 O1 a1 A1', 'user types on nameless parameters';
throws-like { nl(Other.new, 1) }, X::Multi::NoMatch, 'an unmatched one fails' for ^2;

# Literals.
multi fib(0) { 0 }
multi fib(1) { 1 }
multi fib(Int $n) { fib($n - 1) + fib($n - 2) }
is (^12).map({ fib($_) }).join(' '), '0 1 1 2 3 5 8 13 21 34 55 89', 'fib';

multi cmd('add', Int:D $a, Int:D $b) { $a + $b }
multi cmd('mul', Int:D $a, Int:D $b) { $a * $b }
multi cmd(Str:D $op, Int:D $a, Int:D $b) { "no $op" }
is (cmd($_, 3, 4) for <add mul div add x mul>).join(','), '7,12,no div,7,no x,12',
    'string literals beside a fallback';

multi lone('a', $n) { "a$n" }
multi lone('b', $n) { "b$n" }
is (lone($_, 1) for <a b a b>).join(' '), 'a1 b1 a1 b1', 'literals only';
throws-like { lone('c', 1) }, X::Multi::NoMatch, 'no literal matches' for ^2;
is lone('b', 2), 'b2', 'a match after the failure';

# A literal compares the value, and only of its own type.
multi z(0) { 'zero' }
multi z(Real $n) { "real$n" }
is (z($_) for 0, 0e0, 0.0, 1, 0).join(' '), 'zero real0 real0 real1 zero', 'type of a literal';
multi big(100000000000000000000) { 'big' }
multi big(Int $n) { 'other' }
is (big($_) for 100000000000000000000, 1, 10**20).join(' '), 'big other big', 'a big Int literal';
multi neg(-1) { 'minus' }
multi neg(Int $n) { 'other' }
is (neg($_) for -1, 1, -1).join(' '), 'minus other minus', 'a negative literal';

# A variable, a hash element and a redispatch.
my $v = 0;
is (z($v), ++$v && z($v)).join(' '), 'zero real1', 'a variable argument';
multi re(0) { 'zero>' ~ callsame }
multi re(Int $n) { "int$n" }
is (re($_) for 0, 1, 0).join(' '), 'zero>int0 int1 zero>int0', 'callsame from a literal candidate';

# Beside a `where` and a named parameter.
multi w(0, :$k = 'd') { "0$k" }
multi w(Int $n where * > 5, :$k = 'd') { "big$k" }
multi w(Int $n, :$k = 'd') { "small$k" }
is (w(0), w(0, k => 'x'), w(9), w(9, k => 'y'), w(2), w(0)).join(' '),
    '0d 0x bigd bigy smalld 0d', 'literal, where and named together';

# A candidate declared later takes part.
multi late(Int $n) { 'int' }
is late(3), 'int', 'before';
is EVAL('multi late(3) { "three" }; late(3) ~ late(4)'), 'threeint', 'a later literal candidate';
