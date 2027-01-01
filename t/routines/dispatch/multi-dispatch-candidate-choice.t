use Test;
plan 30;

# Which candidate of a multi a call takes: optional arrays, slurpies,
# sub-signatures, `is rw` and coercions (#26032).

{
    my class H {
        multi method f($a) { 0 }
        multi method f($a, @b = [1]) { 1 }
        multi method g(@a, *@r) { 0 }
        multi method g(Positional $a) { 1 }
        multi method h(@a) { 0 }
        multi method h([$x, $y]) { 1 }
    }
    is H.f(5), 0, 'an optional array does not make a method narrower';
    is H.f(5, [2]), 1, '... and takes the call that fills it';
    is H.g([1]), 1, 'a method without a slurpy comes first';
    is H.g([1], 2), 0, '... and the one with it takes more arguments';
    is H.h([1, 2]), 1, 'a sub-signature is narrower than its array';
}

{
    multi s([$x, $y], |) { 1 }
    multi s(@a) { 2 }
    is s([1, 2]), 2, 'a sub-signature does not make up for a slurpy';
    is s([1, 2], 3), 1, '... which takes more arguments';
    multi w(@a) { 2 }
    multi w(@a where 2, *@r) { 1 }
    is w([1, 2]), 1, 'a where does';
}

{
    my class K { }
    my enum E <ea eb>;
    multi f($a is rw) { 'rw' }
    multi f($a) { 'ro' }
    my $x = K;
    my \alias = $x;
    my \value = 5;
    is f($x), 'rw', 'a variable is writable';
    is f(alias), 'rw', 'a term bound to a variable is writable';
    is f(value), 'ro', 'a term bound to a value is not';
    is f(K), 'ro', 'a type of the program is not';
    is f(E), 'ro', 'an enum is not';
    is f(ea), 'ro', 'an enum value is not';
    is f(Int), 'ro', 'a core type is not';
    my class H {
        multi method f($a is rw) { 'rw' }
        multi method f($a) { 'ro' }
    }
    is H.f(ea) ~ H.f(H) ~ H.f($x), 'rororw', 'the same for methods';
    sub only($a is rw) { $a = 5 }
    throws-like { only(ea) }, X::Parameter::RW, 'an only sub refuses an enum value';
    is ea.key, 'ea', '... and leaves it alone';
}

{
    multi c(Str() $a) { 'Str' }
    multi c(Mu $a) { 'Mu' }
    is c(5), 'Str', 'Str() takes an Any';
    is c(Mu), 'Mu', '... and no Mu';
    sub text(Str() $a) { $a }
    is text("é".encode), 'é', 'Str() decodes an encoded string';
    throws-like { text(Blob.new(1)) }, X::Buf::AsStr, '... and refuses another buffer';
}

{
    my $ran = 0;
    multi n(Int $a where { $ran++; True }, Str $b) { 1 }
    multi n($a, $b) { 2 }
    is n(1, 1), 2, 'the second argument does not fit';
    is $ran, 0, '... so the where of the first does not run';
    is n(1, 'a'), 1, 'both fit';
    multi u(Int $a where * > 0, @b) { 1 }
    multi u($a, $b) { 2 }
    is u(Int, 1), 2, 'a type object does not reach the where either';
    multi t(::T $a where { True }, T $b) { 1 }
    multi t($a, $b) { 2 }
    is t(1, 2) ~ t(1, 'a'), '12', 'a later parameter of a captured type';
}

{
    # No candidate takes the number of arguments: refused before the program
    # runs, also when one candidate is narrower than another.
    my $tiers = 'multi f(Int $a) { 1 }; multi f(Cool $a) { 2 };';
    throws-like $tiers ~ 'f()', X::TypeCheck::Argument, 'no argument for candidates of one';
    throws-like $tiers ~ 'f(1, 2)', X::TypeCheck::Argument, 'two arguments for candidates of one';
    throws-like $tiers ~ 'f(Mu)', X::Multi::NoMatch, 'an argument of another type is left to the call';
}
