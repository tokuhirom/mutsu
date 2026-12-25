use v6;
use Test;

# Matching against the code object of a regex with a wrapper runs the wrapper,
# once per match, with `callsame` doing the whole scan (#24241).

plan 29;

{
    my regex g { (D) $<q>=[x] }
    my @log;
    my $h = &g.wrap(-> $c, | { @log.push($c.^name, $c.pos); callsame });
    is ~("aaDx" ~~ &g), 'Dx', 'the match is found through the wrapper';
    is $/.from, 2, '... where the subject has it';
    is @log.join(' '), 'Match 0', '... and the wrapper gets one cursor, at the start';
    is ~$0, 'D', 'positional captures are kept';
    is ~$<q>, 'x', 'named captures are kept';
    @log = ();
    is ~"aDx".match(&g), 'Dx', '.match runs the wrapper too';
    is +@log, 2, '... once';
    @log = ();
    nok "x" ~~ &g, 'a failed match through the wrapper is a failed match';
    is +@log, 2, '... that ran the wrapper';
    nok $/.defined, '... and leaves no $/';
    &g.unwrap($h);
    @log = ();
    ok "aDx" ~~ &g, 'it matches after unwrap';
    is +@log, 0, '... without the wrapper';
}

{
    my regex g { D }
    my @log;
    &g.wrap(-> | { @log.push(1); callsame });
    &g.wrap(-> | { @log.push(2); callsame });
    "aD" ~~ &g;
    is @log.join(' '), '2 1', 'two wrappers run, the last one first';
}

{
    my regex g { D }
    &g.wrap(-> | { die "oops" });
    try { "D" ~~ &g }
    is $!.message, 'oops', 'an exception of the wrapper gets out';
}

class A {
    my regex c { . }
    my regex g { D<c> }
    method m { my $n = 0; &g.wrap(-> | { $n++; callsame }); my $m = "aDx" ~~ &g; "$m $n" }
}
is A.m, 'Dx 1', 'a class body regex, whose lexical rules are still in reach';

{
    my regex many { D }
    my $calls = 0;
    &many.wrap(-> | { $calls++; callsame });
    sub check($what, $got, $expected) {
        is-deeply $got, $expected, $what;
        is $calls, 1, '... runs the wrapper once';
        $calls = 0;
    }
    check '.match with an adverb', "DxD".match(&many, :g).map(*.Str).List, <D D>;
    check '.split', "aDb".split(&many).List, <a b>;
    check '.comb', "aDbD".comb(&many).List, <D D>;
    check '.subst', "aDbD".subst(&many, "-", :g), 'a-b-';
    check '.contains', "aDbD".contains(&many), True;
    check 'when', (do given "aD" { when &many { $/.from } }), 1;
}

{
    my regex plain { D }
    is split(&plain, "aDb").join('|'), 'a|b', 'the split sub takes a named regex';
    my regex bad { D }
    &bad.wrap(-> | { die "oops" });
    try "aDb".split(&bad).eager;
    is $!.message, 'oops', 'an exception of the wrapper gets out of .split';
}
