use v6;
use Test;

# `is item` on an `@` or `%` parameter of a multi candidate: among candidates
# that are equally narrow, the one the arguments fit is called (#24584).

plan 12;

subtest 'one parameter' => {
    plan 11;
    multi f(@a is item) { 'item' }
    multi f(@a)         { 'plain' }
    is f([1, 2]), 'plain', 'an array';
    is f($[1, 2]), 'item', 'an itemized one';
    my @x = 1, 2;
    is f(@x), 'plain', 'an @ variable';
    is f($@x), 'item', 'an @ variable in $';
    my $x = [1, 2];
    is f($x), 'item', 'a $ variable';
    is f((1, 2)), 'plain', 'a list';
    my @m = [1], [2];
    is f(@m[0]), 'item', 'an element';
    is @m.map({ f($_) }).join(' '), 'item item', '$_ over an array';
    my $r = 1..3;
    is f($r), 'item', 'a Range in a variable';
    is f(1..3), 'plain', 'a Range';
    my $t = Array;
    is f($t), 'item', 'a type object in a variable';
}

subtest 'the declaration order does not matter' => {
    plan 2;
    multi f(%a)         { 'plain' }
    multi f(%a is item) { 'item' }
    my %h = a => 1;
    is f(%h), 'plain', 'a hash';
    is f(${ a => 1 }), 'item', 'an itemized one';
}

subtest 'each call is judged by its own argument' => {
    plan 1;
    multi f(@a is item) { 1 }
    multi f(@a)         { 2 }
    my $n = 0;
    $n += f($_ %% 2 ?? [1] !! $[1]) for ^200;
    is $n, 300, 'two hundred calls of one site';
}

subtest 'two parameters' => {
    plan 6;
    multi f(@a is item, @b) { 1 }
    multi f(@a, @b is item) { 2 }
    is f([1], $[1]), 2, 'the second is an item';
    is f($[1], [1]), 1, 'the first is';
    throws-like { f([1], [1]) }, X::Multi::Ambiguous, 'neither is';
    throws-like { f($[1], $[1]) }, X::Multi::Ambiguous, 'both are';

    multi g($a, @b is item) { 1 }
    multi g(@a is item, $b) { 2 }
    is g([1], $[1]), 1, 'candidates no type orders';
    is g($[1], [1]), 2, 'and the other way round';
}

subtest 'the types come first' => {
    plan 4;
    multi f(@a is item) { 1 }
    multi f(Int @a)     { 2 }
    my Int @x = 1, 2;
    is f($@x), 2, 'a narrower type';
    multi g(@a is item) { 1 }
    multi g(@a where { True }) { 2 }
    is g($[1]), 2, 'a where';
    multi h(@a is item) { 1 }
    multi h($a)         { 2 }
    is h([1]), 1, 'a wider type';
    multi d(@a is item) is default { 1 }
    multi d(@a)         { 2 }
    is d([1]), 1, 'is default';
}

subtest 'named parameters' => {
    plan 5;
    multi f(:@a! is item) { 'item' }
    multi f(:@a!)         { 'plain' }
    is f(a => [1]), 'plain', 'an array';
    is f(a => $[1]), 'item', 'an itemized one';
    my $a = [1];
    is f(:$a), 'item', ':$a';
    my @a = 1;
    is f(:@a), 'plain', ':@a';
    multi g($x, :@a is item) { 1 }
    multi g($x, :@a)         { 2 }
    is g(1), 2, 'without the argument';
}

subtest 'methods' => {
    plan 4;
    class A {
        multi method m(@a is item) { 'item' }
        multi method m(@a)         { 'plain' }
    }
    my $x = [1];
    my @x = 1;
    is A.m(@x), 'plain', 'an array';
    is A.m($x), 'item', 'a $ variable';
    role R { multi method m(@a is item) { 'item' } }
    class B does R { multi method m(@a) { 'plain' } }
    is B.m([1]), 'plain', 'the candidate of the class';
    is B.m($[1]), 'item', 'the one of its role stays beside it';
}

subtest 'the candidate not taken is out of the chain' => {
    plan 5;
    multi f(@a is item) { 'a' ~ (callsame() // '-') }
    multi f(@a)         { 'b' ~ (callsame() // '-') }
    multi f($a)         { 'c' ~ (callsame() // '-') }
    is f([1]), 'bc-', 'a sub, an array';
    is f($[1]), 'ac-', 'a sub, an itemized one';
    class D {
        multi method f(@a is item) { 'a' ~ (callsame() // '-') }
        multi method f(@a)         { 'b' ~ (callsame() // '-') }
    }
    is D.f($[1]), 'a-', 'a method';
    class P { multi method f(@a) { 'b' } }
    class C is P { multi method f(@a is item) { 'a' ~ callsame() } }
    is C.f([1]), 'ab', 'the candidate of the parent is no rival';
    is C.f($[1]), 'ab', 'for an item either';
}

is-deeply (sub (@a is item) { @a })([1, 2]), [1, 2], 'an only sub takes any argument';

subtest 'an operator' => {
    plan 2;
    multi infix:<zz>(@a is item, @b) { 'item' }
    multi infix:<zz>(@a, @b)         { 'plain' }
    is ([1] zz [1]), 'plain', 'an array';
    my $x = [1];
    is ($x zz [1]), 'item', 'a $ variable';
}

{
    multi f(@a is item) { 1 }
    multi f(@a)         { 2 }
    my $s = (1, 2).Seq;
    is f($s), 2, 'a Seq is never one item';
}

{
    multi f(@a is item is copy) { @a.push(3); @a.elems }
    multi f(@a)                 { 0 }
    is f($[1, 2]), 3, 'with is copy';
}
