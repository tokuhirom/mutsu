use Test;

# What loading `use Test` asks of the type registry, seen from the outside:
# a role declared under a built-in role's name, the implicit parameters of a
# routine without a signature, and methods called on a type object.
plan 14;

{
    my $suffix = 'one';
    my role R { method tag() { "r-$suffix" } }
    my class C does R { }
    is C.new.tag, 'r-one', 'a composed method sees the scope of its role';
    $suffix = 'two';
    is C.new.tag, 'r-two', '... and the later value of a variable there';
    my role S does R { }
    my class D does S { }
    is D.new.tag, 'r-two', '... through a role in between';
}

{
    my $start = 5;
    my role Counter { has $.n = $start }
    my class K does Counter { }
    is K.new.n, 5, 'the default of a composed attribute sees the scope of its role';
}

{
    my class MyFail does X::Comp { method message() { 'mine' } }
    my $e = MyFail.new;
    ok $e ~~ X::Comp, 'a class of the program does X::Comp';
    is $e.message, 'mine', '... with its own message';
    ok X::Undeclared ~~ X::Comp, 'a built-in exception does it too';
    throws-like 'my $x = $nowhere-declared', X::Undeclared, 'and is thrown as before';
}

{
    my sub all-of { @_.join('-') }
    my sub named-of { %_<x> // 'none' }
    is all-of(1, 2, 3), '1-2-3', 'a routine without a signature takes @_';
    is named-of(:x(7)), 7, '... and %_';
    is &all-of.signature.gist, '(*@_)', '... and its signature shows it';
}

{
    is Any.?close, Nil, '.?close on Any finds nothing';
    dies-ok { Any.close }, '.close on Any dies';
    is Any.elems, 1, 'a method that Any has answers';
}
