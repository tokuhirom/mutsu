use Test;

# `::T` is bound anew by every call of a method, also of one whose earlier
# calls left it in a cache.

plan 11;

class A {
    method type-of(::T $x)        { T }
    method typed(::T $x)          { my T $y = $x; $y }
    method same(::T $x, T $y)     { "$x$y" }
    method own(::T $:)            { T }
}
class B is A { }

is-deeply (1, 2, 'a', 2.5).map({ A.new.type-of($_) }).List, (Int, Int, Str, Rat),
    'the captured type, a new object each time';
is-deeply (1, 'a').map({ A.type-of($_) }).List, (Int, Str), 'the same on the type object';
is-deeply (1, 'a', 2).map({ A.new.typed($_) }).List, (1, 'a', 2), 'a variable of the captured type';
is-deeply (1, 2).map({ A.new.same($_, 3) }).List, ('13', '23'), 'a parameter of the captured type';
dies-ok { A.new.same(1, 'x') }, 'which refuses another type, after calls that fit';
is-deeply (A.new, B.new, A.new).map(*.own).List, (A, B, A), 'the captured type of the invocant';

my &pointy = -> ::T $x { T };
is-deeply (pointy(1), pointy('a')), (Int, Str), 'a pointy block in a variable';
is-deeply (1, 'a').map(-> ::T $x { T }).List, (Int, Str), 'a pointy block given to map';
my $second = -> $y, ::T $x { T };
is-deeply $second(1, 'a'), Str, 'a capture on a later parameter';

{
    my class A { method me(::T $:) { T }; method named(::T $s: $x) { T } }
    is-deeply (^3).map({ A.new.me === A }).List, (True, True, True),
        'a capture on an unnamed invocant';
    is-deeply (^3).map({ A.new.named(1) === A }).List, (True, True, True),
        'and on a named one';
}
