use Test;

# #20004: mixing in a role a value already does composes it again, as a layer
# of its own around the value (`Int+{R}+{R}`), with fresh attributes -- for a
# plain value, an object, an anonymous sub and a named routine alike.
# Expectations are rakudo 2026.11's.

plan 20;

role CP { has $.d is rw; method hi { 'hi' ~ ($.d // '') } }
role Q { }

{
    my $x = 1 but CP;
    $x.d = 3;
    my $y = $x but CP;
    is $y.^name, 'Int+{CP}+{CP}', 'a value mixed with a role it does gets a second layer';
    nok $y.d.defined, '... whose attribute starts fresh';
    is $x.d, 3, '... leaving the original alone';
    $y.d = 7;
    is $y.hi, 'hi7', '... and the outer layer answers';
    is $y + 1, 2, '... while it is still its value';
    ok $y ~~ CP & Int, '... that does the role';
    is-deeply $y.^roles.map(*.^name).List, <CP CP Real Numeric>, '.^roles lists both layers';
    is-deeply $y.^mro.map(*.^name).List, ('Int+{CP}+{CP}', 'Int+{CP}', 'Int', 'Cool', 'Any', 'Mu'),
        '.^mro has a level per layer';
    is-deeply $y.^attributes.map(*.name).List, <$!d $!d $!value>, '.^attributes has each layer\'s';
    ok $y.WHAT =:= ((1 but CP) but CP).WHAT, 'the layered type is one type';
    nok $y.WHAT =:= (1 but CP).WHAT, '... not the single-layer one';
}

is (((1 but CP) but Q) but CP).^name, 'Int+{CP}+{Q}+{CP}', 'a role after another one is layered too';
is (('x' but CP) but CP).^name, 'Str+{CP}+{CP}', 'a Str';

{
    class A { }
    my $a = A.new;
    $a does CP; $a does CP;
    is $a.^name, 'A+{CP}+{CP}', 'an object';
}

{
    my $s = sub ($n) { $n * 2 };
    $s does CP; $s does CP;
    is $s.^name, 'Sub+{CP}+{CP}', 'an anonymous sub';
    is $s(4), 8, '... still calls';
}

{
    sub t { 42 }
    &t does CP;
    &t.d = 5;
    &t does CP;
    is &t.^name, 'Sub+{CP}+{CP}', 'a named routine keeps both layers';
    nok &t.d.defined, '... the outer one fresh';
    is t(), 42, '... and still calls';
}

{
    proto sub fam(|) {*}
    multi sub fam(Int $x) { 1 }
    multi sub fam(Str $x) { 2 }
    my $c = &fam.candidates[1];
    $c does CP; $c does CP;
    is &fam.candidates[1].^name, 'Sub+{CP}+{CP}', 'a candidate keeps both layers';
}
