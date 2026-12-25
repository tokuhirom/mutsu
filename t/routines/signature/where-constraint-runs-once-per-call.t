use v6;
use Test;

# A call of an `only` sub runs each `where` clause and each default once,
# whichever route the call takes: the first call from a `.map` block used to
# match the arguments before it bound them (#23873).

plan 14;

{
    my $n = 0;
    sub both($a, $b = $a, $c where { $n++; $c == $b } = $b) { "$a$b$c" }
    is (^2).map({ both(1) }).join, '111111', 'a clause that reads earlier defaulted parameters';
    is $n, 2, '... runs once per call';
}
{
    my $n = 0;
    sub named(:$c where { $n++; True } = 3) { $c }
    is (^2).map({ named() }).join, '33', 'a named parameter with a clause and a default';
    is $n, 2, '... runs its clause once per call';
}
{
    my $n = 0;
    sub positional($c where { $n++; True }) { $c }
    is (^2).map({ positional(1) }).join, '11', 'a positional parameter with a clause';
    is $n, 2, '... runs its clause once per call';
}
{
    my $n = 0;
    sub defaults(:$a = $n++, :$b where { True } = $n++) { "$a$b" }
    is (^3).map({ defaults() }).join('|'), '01|23|45', 'defaults with side effects';
    is $n, 6, '... run once per call';
}
{
    my $n = 0;
    sub uc($x, :$c where { $n++; True } = 3) { "u$x$c" }
    is (^2).map({ uc('a') }).join, 'ua3ua3', 'a sub that hides a builtin';
    is $n, 2, '... runs its clause once per call';
}
{
    sub refused(:$c where { $c > 2 }) { $c }
    my @m = (^2).map({ try refused(c => 1); $!.message });
    is @m.grep(/'Constraint type check failed'/).elems, 2, 'a clause that says no refuses every call';
}

# A routine named through its package is looked up at run time.
{
    module M { our sub f(Int $c) { $c } }
    try M::f('a');
    isa-ok $!, X::TypeCheck::Binding::Parameter, 'M::f("a") fails at its bind';
    is $!.message, q[Type check failed in binding to parameter '$c'; expected Int but got Str ("a")],
        '... and says which parameter refused';
    try M::f('a', 1);
    is $!.message, 'Too many positionals passed; expected 1 argument but got 2', 'the count is checked too';
}
