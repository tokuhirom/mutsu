use Test;

# A warm multi winner on the typed tier (#22600) still has its dispatcher
# when the program can redispatch: from its own body, and from a routine it
# calls, as on rakudo.

plan 7;

my @seen;
sub defer-from-callee() { nextsame }
multi sub f(Int:D $x) { defer-from-callee(); 'int' }
multi sub f(Any $x) { @seen.push($x); 'any' }
{
    # Where the call returns to afterwards is #23050; this pins only that
    # the warm winner still has its dispatcher.
    f($_) for ^20;
    is @seen.elems, 20, 'nextsame in a called routine reached the next candidate each call';
}

multi sub g(Int:D $x) { 'int>' ~ callsame }
multi sub g(Any $x) { 'any' }
{
    my $r;
    $r = g($_) for ^20;
    is $r, 'int>any', 'callsame in the warm winner';
}

multi sub h(Int:D $x) { $x < 1 ?? 0 !! $x + samewith($x - 1) }
{
    my $r;
    $r = h($_) for ^20;
    is $r, 190, 'samewith in the warm winner';
}

# `nextsame` / `nextwith` return from the candidate that calls them, also
# from the middle of an expression.
multi sub n(Int:D $x) { 'int>' ~ nextsame }
multi sub n(Cool:D $x) { 'cool>' ~ nextsame }
multi sub n(Any $x) { "any $x" }
{
    my @r;
    @r.push(n($_)) for ^4;
    is @r.join(','), 'any 0,any 1,any 2,any 3', 'nextsame inside an expression';
}

multi sub w(Int:D $x) { my $s = $x; nextwith($s + 1); 'after' }
multi sub w(Any $x) { "any $x" }
{
    my @r;
    @r.push(w($_)) for ^4;
    is @r.join(','), 'any 1,any 2,any 3,any 4', 'nextwith leaves the candidate';
}

multi sub t(Int:D $x --> Str) { nextsame }
multi sub t(Any $x) { 42 }
{
    my @r;
    @r.push((try t($_)) // $!.^name) for ^3;
    is @r.unique.join(','), 'X::TypeCheck::Return', 'the deferred value is checked against the return type';
}

multi sub c(Int:D $x) { nextsame if $x > 1; 'small' }
multi sub c(Any $x) { "any $x" }
{
    my @r;
    @r.push(c($_)) for ^4;
    is @r.join(','), 'small,small,any 2,any 3', 'a conditional nextsame';
}
