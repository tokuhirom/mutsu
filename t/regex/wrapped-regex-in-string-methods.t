use v6;
use Test;

# A `.wrap`ped named regex given to a string method, or interpolated into
# another pattern (#24271).

plan 38;

my @log;
sub log-of(&code) { @log = (); my $value = code(); ($value, @log.join(' ')) }

{
    my regex g1 { D }
    &g1.wrap(-> |c { @log.push('w'); callsame });

    is-deeply log-of({ 'xDyD'.subst(&g1, 'q') }), ('xqyD', 'w'), '.subst';
    is-deeply log-of({ 'xDyD'.subst(&g1, 'q', :g) }), ('xqyq', 'w'), '.subst(:g) runs the wrapper once';
    is-deeply log-of({ 'xDyD'.subst(&g1, { "[$/]" }, :g) }), ('x[D]y[D]', 'w'), '.subst with a block that reads $/';
    is-deeply log-of({ 'xDD'.subst(&g1, 'q', :nth(2)) }), ('xDq', 'w'), '.subst(:nth)';
    is-deeply log-of({ 'xy'.subst(&g1, 'q') }), ('xy', 'w'), '.subst without a match';
    is-deeply log-of({ 'xDyD'.comb(&g1).join(',') }), ('D,D', 'w'), '.comb';
    is-deeply log-of({ 'xDyD'.comb(&g1, 1).join(',') }), ('D', 'w'), '.comb with a limit';
    is-deeply log-of({ 'xDyDz'.split(&g1).join(',') }), ('x,y,z', 'w'), '.split';
    is-deeply log-of({ 'xD'.contains(&g1) }), (True, 'w'), '.contains';
    is-deeply log-of({ 'x'.contains(&g1) }), (False, 'w'), '.contains without a match';
    is-deeply log-of({ 'xDyD'.trans(&g1 => 'q') }), ('xqyq', 'w'), '.trans';
    is-deeply log-of({ 'xDyD'.match(&g1, :g).join(',') }), ('D,D', 'w'), '.match(:g)';
    is-deeply log-of({ 'xDyD'.match(&g1, :c(2)).from }), (3, 'w'), '.match(:c)';

    'xDyD'.match(&g1, :g);
    is $/.elems, 2, '$/ after .match(:g)';
    'xD'.subst(&g1, 'q');
    is $/.from, 1, '$/ after .subst';
}

{
    my @pos;
    my regex g2 { D }
    &g2.wrap(-> |c { @pos.push(c[0].pos); callsame });
    'xDyD'.match(&g2, :c(2));
    'xDyD'.subst(&g2, 'q');
    is-deeply @pos, [2, 0], 'the cursor stands where the search starts';
}

{
    my @matches;
    my regex g3 { D }
    &g3.wrap(-> |c { my $m := callsame; @matches.push($m.from); $m });
    'xDyD'.match(&g3, :g);
    'xxDyD'.subst(&g3, 'q', :g);
    is-deeply @matches, [1, 2], 'callsame answers the first match';
}

{
    my regex g4 { { @log.push('in') } D }
    is-deeply log-of({ 'D'.subst(&g4, 'q') }), ('q', 'in'), 'a code block without a wrapper';
    &g4.wrap(-> |c { @log.push('w'); callsame });
    is-deeply log-of({ 'D'.subst(&g4, 'q') }), ('q', 'w in'), 'a code block runs once in .subst';
    is-deeply log-of({ 'D'.contains(&g4) }), (True, 'w in'), 'and in .contains';
    is-deeply log-of({ 'DD'.match(&g4, :g).elems }), (2, 'w in in in'), 'and once per attempt in .match(:g)';
    is-deeply log-of({ 'aDb'.split(&g4).join(',') }), ('a,b', 'w in in in in'), 'and in .split';
}

{
    my regex g5 { D }
    &g5.wrap(-> |c { @log.push('w'); callsame });
    my $q = &g5;
    my &h = &g5;
    is-deeply log-of({ ~('xD' ~~ / x <$q> /) }), ('xD', 'w'), '<$q>';
    is-deeply log-of({ ~('xD' ~~ / x $q /) }), ('xD', 'w'), '$q';
    is-deeply log-of({ ~('xD' ~~ / x <&h> /) }), ('xD', 'w'), '<&h>';
    is-deeply log-of({ ~('xD' ~~ / x <.&h> /) }), ('xD', 'w'), '<.&h>';
    is-deeply log-of({ ~('xD' ~~ / x $(&g5) /) }), ('xD', 'w'), '$(&g5)';
    is-deeply log-of({ ~('xD' ~~ / x <{ &g5 }> /) }), ('xD', 'w'), '<{ &g5 }>';
    my @a = &g5, 'z';
    is-deeply log-of({ ~('xD' ~~ / x @a /) }), ('xD', 'w'), '@a';
}

{
    my regex g6 { D }
    my $handle = &g6.wrap(-> |c { @log.push('w'); callsame });
    &g6.unwrap($handle);
    my $q = &g6;
    is-deeply log-of({ 'xD'.subst(&g6, 'q') }), ('xq', ''), '.subst after .unwrap';
    is-deeply log-of({ ~('xD' ~~ / x <$q> /) }), ('xD', ''), '<$q> after .unwrap';
}

# A regex is declared before the INIT and CHECK phasers of its scope run.
my regex early { D }
my $in-init = INIT { ('aD' ~~ /<early>/).Str ~ ' ' ~ &early.raku.trim };
is $in-init, 'D regex early { D }', 'INIT reads and calls a regex';
my $in-check = CHECK { &early.raku.trim };
is $in-check, 'regex early { D }', 'CHECK reads a regex';
{
    my rule nested { D }
    my $value = INIT { &nested.name };
}

{
    my $r = /D/;
    $r.wrap(-> |c { @log.push('w'); callsame });
    is-deeply log-of({ ~('xD' ~~ / x <$r> /) }), ('xD', 'w'), '<$r> of an anonymous regex';
    is-deeply log-of({ ~('xD' ~~ / x $r /) }), ('xD', 'w'), '$r of an anonymous regex';
    is-deeply log-of({ ~('xD' ~~ / x <{ $r }> /) }), ('xD', 'w'), '<{ $r }> of an anonymous regex';
}

{
    my regex once { D { @log.push('in') } }
    &once.wrap(-> |c { @log.push('w'); callsame });
    is-deeply log-of({ split(&once, 'aDb', 2, :v).elems }), (3, 'w in'), 'split as a sub';
}

my regex plain { D }
is ~('xD' ~~ / x $(&plain) /), 'xD', 'a named regex as the value of $( )';
