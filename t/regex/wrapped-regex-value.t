use v6;
use Test;

# `.wrap` on a regex reaches a match that uses the regex as a VALUE, not only
# a `<name>` call in a pattern: the wrapper runs once, with one argument, a
# cursor that has not started (#24241).

plan 45;

my @log;
sub logged(&code) { @log = (); my $answer = code(); ($answer, @log.join(',')) }

{
    my regex g { D }
    &g.wrap(-> |c { @log.push: c.elems ~ c[0].^name; callsame });
    my ($found, $log) = logged { "xD" ~~ &g };
    is $found, 'D', '~~ &g answers the Match of callsame';
    is $found.from, 1, '... found by scanning';
    is $log, '1Match', '... and calls the wrapper once, with a cursor';
    my $value = &g;
    is logged({ "D" ~~ $value })[1], '1Match', 'through a variable';
    is logged({ "xD".match(&g).from }), (1, '1Match'), '.match';
    is logged({ "xDD".match(&g, :g).elems }), (2, '1Match'), '.match(:g) calls the wrapper once';
    is logged({ "xDD".match(&g, :2nd).from }), (2, '1Match'), '.match(:2nd)';
    is logged({ "xDD".subst(&g, 'q') }), ('xqD', '1Match'), '.subst';
    is logged({ "xDD".subst(&g, 'q', :g) }), ('xqq', '1Match'), '.subst(:g)';
    is logged({ "xDD".comb(&g).join('|') }), ('D|D', '1Match'), '.comb';
    is logged({ "aDb".split(&g).join('|') }), ('a|b', '1Match'), '.split';
    is logged({ so "aDb".contains(&g) }), (True, '1Match'), '.contains';
    is logged({ <aD b>.grep(&g).elems }), (1, '1Match,1Match'), '.grep, once per element';
    is logged({ "Dx".trans(&g => 'q') }), ('qx', '1Match'), '.trans';
    is logged({ so "D" ~~ (&g & /D/) }), (True, '1Match'), 'in a junction';
    is logged({ my $r = 0; given "D" { when &g { $r = 1 } }; $r }), (1, '1Match'), 'when &g';
    is logged({ so "x" ~~ &g }), (False, '1Match'), 'no match';
}

{
    my regex c { (D) $<e>=[E] }
    &c.wrap(-> |c { callsame });
    ok "xDE" ~~ &c, 'a wrapped regex with captures matches';
    is $0, 'D', '$0 is set';
    is $<e>, 'E', '... and $<e>';
    is $/.from, 1, '... and $/';
}

{
    my regex h { D }
    my $inner = &h.wrap(-> |c { @log.push: 1; callsame });
    my $outer = &h.wrap(-> |c { @log.push: 2; callsame });
    is logged({ ~("D" ~~ &h) }), ('D', '2,1'), 'the wrapper added last runs first';
    &h.unwrap($outer);
    is logged({ ~("D" ~~ &h) }), ('D', '1'), '.unwrap takes one off';
    &h.unwrap($inner);
    is logged({ ~("D" ~~ &h) }), ('D', ''), '... and the other';
}

{
    my regex k { D }
    &k.wrap(-> |c { die 'from the wrapper' });
    throws-like { "D" ~~ &k }, Exception, message => 'from the wrapper', 'an exception of the wrapper gets out of ~~';
    throws-like { "D".match(&k) }, Exception, message => 'from the wrapper', '... of .match';
    throws-like { "D".comb(&k).elems }, Exception, message => 'from the wrapper', '... of .comb';
}

{
    my $r = /D/;
    my $same = $r;
    my $other = /D/;
    nok $r.is-wrapped, 'a literal is not wrapped';
    my $handle = $r.wrap(-> |c { @log.push: 'w'; callsame });
    ok $r.is-wrapped, 'a regex literal can be wrapped';
    is logged({ ~("D" ~~ $r) }), ('D', 'w'), '... and ~~ runs the wrapper';
    is logged({ ~("D" ~~ $same) }), ('D', 'w'), 'through another variable';
    is logged({ ~("D" ~~ $other) }), ('D', ''), 'a second literal of the same text has no wrapper';
    is logged({ "xD".match($r).from }), (1, 'w'), '.match';
    is logged({ "xD".subst($r, 'q') }), ('xq', 'w'), '.subst';
    is logged({ "aDb".split($r).join('|') }), ('a|b', 'w'), '.split';
    is logged({ <D a>.first($r) }), ('D', 'w'), '.first';
    isa-ok $r, Regex, '... which all leave the variable alone';
    $_ = 'D';
    is logged({ ?$r }), (True, 'w'), 'as a boolean, against $_';
    $r.unwrap($handle);
    nok $r.is-wrapped, 'unwrapped again';
    is logged({ ~("D" ~~ $r) }), ('D', ''), '... and matches without the wrapper';
    my token t($n) { D }
    is &t.signature.raku, ':(Mu $:: Mu $n, *%_)', 'an untyped parameter of a token is Mu';
}

{
    { my regex p { D }; &p.wrap(-> |c { @log.push: 'w'; callsame }); is logged({ ~("D" ~~ /<p>/) })[1], 'w', 'a wrapped regex of a block' }
    { my regex p { D }; is logged({ ~("D" ~~ /<p>/) })[1], '', '... leaves one of the same name in the next block alone' }
    { my regex p { D }; is logged({ ~("D" ~~ &p) })[1], '', '... also as a value' }
}

sub each-call(Bool $wrap) {
    my regex p { D }
    &p.wrap(-> |c { @log.push: 'w'; callsame }) if $wrap;
    logged({ ~("D" ~~ &p) })[1]
}
is (each-call(True), each-call(False)), ('w', ''), 'each call of a sub has its own regex';
