use v6;
use Test;

# An element that holds a Proxy runs its FETCH and STORE.
my $h = 1;
sub p() is raw { Proxy.new(FETCH => { $h }, STORE => -> $, $n { $h = $n * 2 }) }

{
    my @a; @a[0] := p(); $h = 1;
    is (@a[0] = 5), 10, 'an assignment to an array element answers the FETCHed value';
    $h = 1; @a>>++; is $h, 4, '@a>>++ runs STORE';
    $h = 5; @a>>--; is $h, 8, '@a>>-- too';
}
{
    my %a; %a<x> := p(); $h = 1;
    is (%a<x> = 5), 10, 'an assignment to a hash element answers the FETCHed value';
    $h = 1; .value++ for %a; is $h, 4, '.value++ for %a runs STORE';
    $h = 1; .value = 3 for %a; is $h, 6, '.value = 3 for %a too';
    $h = 1; my @seen; for %a -> $p { @seen.push("$p") }
    is @seen, "x\t1", 'a pair of %a prints the FETCHed value';
}

done-testing;
