use Test;

# A warm multi winner on the typed tier (#22600) still has its dispatcher
# when the program can redispatch: from its own body, and from a routine it
# calls, as on rakudo.

plan 3;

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
