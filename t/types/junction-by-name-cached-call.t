use Test;

# A Junction passed by name to an `Any` parameter threads the call, however it
# is written and whether or not the call is served from the light-call cache.

plan 18;

sub mixed($q, :$x) { "$q-{$x.raku}" }
sub listy(*@r, :$x) { "{@r}-{$x.raku}" }
sub whole($q, Mu :$x) { $x.WHAT.^name }
sub hash($q, *%o) { %o<x>.WHAT.^name }

my $j = 1 | 2;
for 1, 2 -> $pass {
    for 1 { is mixed(1, x => 5), '1-5', "a plain call first ($pass)" }
    is mixed(1, x => (1 | 2)).raku, 'any("1-1", "1-2")', "a junction by name ($pass)";
    is mixed(1, x => $j).raku, 'any("1-1", "1-2")', "a variable holding one ($pass)";
    is mixed($j, x => 5).raku, 'any("1-5", "2-5")', "a positional variable ($pass)";
    is listy(1, x => 5), '1-5', "a plain call with a *\@r ($pass)";
    is listy(1, x => (1 | 2)).raku, 'any("1-1", "1-2")', "a junction beside a *\@r ($pass)";
    is listy(1, x => $j).raku, 'any("1-1", "1-2")', "a variable beside a *\@r ($pass)";
    is whole(1, x => $j), 'Junction', "a Mu parameter takes it whole ($pass)";
    is hash(1, x => $j), 'Junction', "and so does a *\%o ($pass)";
}
