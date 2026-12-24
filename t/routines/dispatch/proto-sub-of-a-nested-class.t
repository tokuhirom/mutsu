use Test;

# The body of a class nested in a block runs again for each entry of the block:
# its own `our proto` is not a redeclaration.

plan 7;

{
    class A {
        our proto sub a(|) { * }
        our multi sub a(Int $x) { 'Int ' ~ $x }
        our multi sub a(Str $x) { 'Str ' ~ $x }
    }
    is A::a(3), 'Int 3', 'the first candidate of a proto in a nested class';
    is A::a('x'), 'Str x', 'the second candidate of it';
}

my @seen;
for 1..2 {
    my class B {
        our proto sub b(|) { * }
        our multi sub b(Int $x) { "Int $x" }
    }
    @seen.push: B::b($_);
}
is-deeply @seen, ['Int 1', 'Int 2'], 'a lexical class in a loop body';

sub f($x) {
    my package P {
        our proto sub p(|) { * }
        our multi sub p(Int $y) { "p $y" }
    }
    P::p($x)
}
is f(1), 'p 1', 'a package in a routine';
is f(2), 'p 2', '... called again';

throws-like 'our proto sub q(|) { * }; our proto sub q(|) { * }', X::Redeclaration,
    'two protos of one name are still refused';
throws-like '{ class C { our proto sub q(|) { * }; our proto sub q(|) { * } } }', X::Redeclaration,
    '... also in a nested class';
