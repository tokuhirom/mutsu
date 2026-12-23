use Test;

# `$junction ~~ $matcher` calls the matcher's ACCEPTS with the junction: a type
# over Junction, or an ACCEPTS with a parameter a junction binds to, takes it
# whole, and everything else threads over the eigenstates (#23210).

my $any = any(1, 2);

subtest 'a type over Junction takes the junction whole', {
    ok  $any ~~ Junction, 'Junction';
    ok  $any ~~ Junction:D, 'Junction:D';
    nok $any ~~ Junction:U, 'Junction:U';
    ok  none(1, 2) ~~ Junction:D, 'a none junction';
    nok $any !~~ Junction:D, '!~~ negates it';
    subset J of Junction;
    subset JJ of J;
    subset JD of Junction:D;
    subset Truthy of Junction where { .Bool };
    ok  $any ~~ J, 'a subset of Junction';
    ok  $any ~~ JJ, 'a subset of a subset of Junction';
    ok  $any ~~ JD, 'a subset of Junction:D';
    ok  $any ~~ J:D, 'a subset with a smiley';
    ok  any(0, 1) ~~ Truthy, 'a where clause that accepts';
    nok any(0, 0) ~~ Truthy, 'a where clause that refuses';
    nok 1 ~~ J, 'an Int is no Junction';
    is-deeply J.ACCEPTS($any), True, 'called as a method';
    is-deeply infix:<~~>($any, Junction), True, 'called as a routine';
    is-deeply &infix:<~~>($any, Junction), True, 'called through the code value';
    is-deeply ([~~] $any, Junction), True, 'as a reduction';
    is-deeply ($any Z~~ Junction).List, (True,), 'as a zip';
    is (1, $any).grep(J).elems, 1, 'grep with a subset';
    is (do given $any { when Junction:D { 'J' }; default { 'no' } }), 'J', 'when';
}

subtest 'every other type threads', {
    ok  any(1, 'a') ~~ Int:D, 'any';
    nok all(1, 'a') ~~ Int:D, 'all';
    nok none(1, 2) ~~ Mu, 'Mu threads too';
    ok  $any ~~ Mu, 'and answers for an any';
    nok $any ~~ (Junction | Str), 'a junction matcher sees the eigenstates';
    nok any(1, 2) ~~ all(1, 2), 'the topic junction threads first';
}

subtest 'a user ACCEPTS', {
    my $calls = 0;
    class Whole { method ACCEPTS(Mu $x) { $calls++; $x ~~ Junction } }
    ok  $any ~~ Whole, 'a Mu parameter takes the junction';
    is  $calls, 1, 'in one call';
    ok  $any ~~ Whole.new, 'on an instance';
    nok $any !~~ Whole, 'negated';
    class Kid is Whole { }
    ok  $any ~~ Kid, 'inherited';
    class Typed { method ACCEPTS(Junction:D $x) { 'J' } }
    is-deeply $any ~~ Typed, True, 'a Junction parameter';
    class Multi { multi method ACCEPTS(Junction $x) { True } }
    ok  $any ~~ Multi, 'a multi candidate over Junction';
    class Capture { method ACCEPTS(|c) { c[0] ~~ Junction } }
    ok  $any ~~ Capture, 'a capture';
    class Each { method ACCEPTS($x) { $x ~~ Junction } }
    nok $any ~~ Each, 'an Any parameter threads';
    role Mixed { method ACCEPTS(Mu $x) { $x ~~ Junction } }
    my $mixed = 5 but Mixed;
    ok  $any ~~ $mixed, 'from a role mixed into a value';
}

subtest 'the answer of a matcher is read through its Bool', {
    class No { method Bool { False } }
    class Picky { method ACCEPTS($x) { No.new } }
    is-deeply 1 ~~ Picky, False, 'a type object';
    is-deeply 1 ~~ Picky.new, False, 'an instance';
    is-deeply 1 !~~ Picky, True, 'negated';
    nok $any ~~ Picky, 'a junction topic';
    nok 1 ~~ (Picky | Str), 'in a junction of matchers';
    is (1, 2).grep(Picky).elems, 0, 'grep';
    is (do given 1 { when Picky { 'in' }; default { 'out' } }), 'out', 'when';
    nok 1 ~~ { No.new }, 'a block';
    nok 1 ~~ -> $x { No.new }, 'a pointy block';
    subset Never where { No.new };
    nok 1 ~~ Never, 'a subset where clause';
    sub f($x where { No.new }) { 1 }
    dies-ok { f(1) }, 'a parameter where clause';
    nok 'a' ~~ /a <?{ No.new }>/, 'a regex assertion';
    class Loud { method Bool { die 'boo' } }
    class Raises { method ACCEPTS($x) { Loud.new } }
    throws-like { 1 ~~ Raises }, X::AdHoc, message => 'boo', 'a Bool that dies';
}

subtest 'a lone multi candidate over Junction', {
    class C { multi method m(Junction $x) { 'J' } }
    is-deeply C.m($any), 'J', 'takes the junction whole';
    is-deeply C.new.m($any), 'J', 'on an instance';
}

done-testing;
