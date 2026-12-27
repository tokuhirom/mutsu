use Test;

# Each kind of code object does the role `Routine::Wrapped` once it is wrapped,
# and what the program mixes into a routine stays on that object.

plan 42;

my constant W = '+{Routine::Wrapped}';

{
    my $r = /D/;
    $r.wrap(-> |c { callsame });
    is $r.^name, 'Regex' ~ W, 'an anonymous regex';
    is /D/.^name, 'Regex', 'not another one';
    is $r.WRAPPERS.elems, 2, 'its wrapper and itself';
    ok 'D' ~~ $r, 'it matches';
}

{
    my class A { has $.x = 3; method m { 1 }; multi method n(Int) { 1 }; multi method n(Str) { 2 } }
    A.^lookup('x').wrap(-> |c { callsame() + 1 });
    is A.^lookup('x').^name, 'Method' ~ W, 'an accessor';
    is A.new.x, 4, 'with its wrapper';
    A.^lookup('n').wrap(-> |c { callsame() + 1 });
    is A.^lookup('n').^name, 'Method' ~ W, 'a multi method';
    is A.^lookup('n').candidates.map(*.^name).join(' '), 'Method Method', 'not its candidates';
    is A.n('a'), 3, 'called through the wrapper';
    A.^lookup('m').wrap(-> |c { callsame() + 1 });
    my $w = A.^lookup('m').WRAPPERS;
    is $w.elems, 2, '.WRAPPERS of a method';
    is $w[1](A), 1, 'whose last one is the method itself';
    is $w[1](A.new), 1, '... on an object too';
    is $w[1].^name, 'Method', 'unwrapped';
    is A.m, 2, 'the method stays wrapped';
}

{
    Str.^lookup('uc').wrap(-> |c { callsame() ~ '!' });
    is Str.^lookup('uc').^name, 'Method' ~ W, 'a method of a built-in class';
    is 'a'.uc, 'A!', 'with its wrapper';
    is Str.^lookup('lc').^name, 'Method', 'not another method';
}

{
    my role R { }
    my class A { has $.x = 3; multi method m(Int) { 1 }; multi method m(Str) { 2 } }
    A.^lookup('x') does R;
    ok A.^lookup('x') ~~ R, 'a role mixed into an accessor';
    is A.new.x, 3, 'which answers';
    A.^lookup('m') does R;
    ok A.^lookup('m') ~~ R, 'into a multi method';
    is-deeply A.^lookup('m').candidates.map(* ~~ R).List, (False, False), 'not into its candidates';
    is A.m('a'), 2, 'which dispatches';
    Str.^lookup('flip') does R;
    ok Str.^lookup('flip') ~~ R, 'into a built-in method';
}

{
    sub f { 1 }
    throws-like { &f.WRAPPERS }, X::Method::NotFound, 'a routine never wrapped has no WRAPPERS';
    my $h = &f.wrap(-> |c { callsame() + 1 });
    &f.wrap(-> |c { callsame() * 5 });
    is f(), 10, 'two wrappers';
    is &f.WRAPPERS.map(*.^name).join(' '), 'Block Block Sub', 'WRAPPERS lists them and the routine';
    is &f.WRAPPERS.^name, 'IterationBuffer', 'in a buffer';
    my &o = &f.WRAPPERS[2];
    is o(), 1, 'the routine without its wrappers';
    is f(), 10, 'which keeps them';
    &f.unwrap($h);
    is &f.WRAPPERS.elems, 2, 'an .unwrap takes one out';
}

{
    my @seen;
    for ^2 {
        my sub f { 1 }
        @seen.push: &f.^name;
        &f.wrap(-> |c { callsame });
        @seen.push: &f.^name;
    }
    is-deeply @seen, ['Sub', 'Sub' ~ W, 'Sub', 'Sub' ~ W], 'each entry of a scope makes a new sub';
}

{
    my role R { }
    my @seen;
    for ^2 {
        my sub begun { 1 }
        BEGIN { &begun does R }
        @seen.push: &begun ~~ R;
        &begun.wrap(-> |c { callsame });
        @seen.push: &begun.^name.contains('Wrapped');
    }
    is-deeply @seen, [True, True, True, True], 'which has what a BEGIN mixed in';
}

{
    my regex h { D }
    my $calls = 0;
    &h.wrap(-> |c { $calls++; callsame });
    is ('xD' ~~ / x <y={ &h }> /)<y>.Str, 'D', '<y={ &h }>';
    is $calls, 1, 'calls the wrapper';
    $calls = 0;
    is ('xD' ~~ / x <y=@(&h, 'q')> /)<y>.Str, 'D', "<y=@(\&h, 'q')>";
    is $calls, 1, 'calls it, too';
    is ('xq' ~~ / x <y=@(&h, 'q')> /)<y>.Str, 'q', 'and tries the other element';
}

{
    ok Str.^lookup('chars').is_dispatcher, 'a built-in method is a dispatcher';
    is Int.^lookup('Str').candidates[0].^name, 'Method', 'its candidates are methods';
    is Str.^lookup('chars').assuming('abc')(), 3, '.assuming of it';
    is Str.^lookup('chars')('ab'), 2, 'a call of it';
    nok Str.^lookup('chars').yada, 'it is no stub';
}
