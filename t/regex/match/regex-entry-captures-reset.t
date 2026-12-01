use Test;

# Each start position of an unanchored scan is one engine entry over reused
# scratch state, and the entry that matches hands its captures out by move.
# A failed start's captures, and an earlier match's, must never show through.

plan 14;

{
    ok 'aab' ~~ / (a) b /, 'a later start matches after a failed one captured';
    is ~$0, 'a', 'its capture is its own';
    is $/.from, 1, 'from the start that matched';
    is $/.list.elems, 1, 'no capture left over from the failed start';
}

{
    ok 'x=1 y=2' ~~ / $<k>=(\w) '=' $<v>=(\d) /, 'named captures at the first start';
    is ~$<k>, 'x', 'named key';
    ok 'zz' ~~ / z /, 'a capture-free pattern next';
    is $/.hash.elems, 0, 'no named capture carried over from the earlier match';
    is $/.list.elems, 0, 'no positional capture carried over either';
}

{
    my @m = 'k1 k22 k333' ~~ m:g/ k (\d+) /;
    is @m.map({ ~.[0] }).join(','), '1,22,333', ':g captures stay per match';
}

{
    my $s = 'ab ab ab';
    is $s.subst(/ (a)(b) /, { "$1$0" }, :g), 'ba ba ba', 'subst :g sees each match\'s captures';
    my @w = 'a1b22c'.comb(/ <alpha> (\d*) /, :match).map({ ~.[0] });
    is @w.join('|'), '1|22|', 'comb :match keeps each match\'s captures';
}

{
    ok 'abc' ~~ / :my $x = 0; [ (\w) { $x++ } ]+ /, 'a run with code and a quantified capture';
    is $0.elems, 3, 'quantified capture is whole after the move';
}
