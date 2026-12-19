use Test;

# A role's own rule wins over the same-named rule of a role it does (#22773),
# whether the role is composed into a grammar or mixed into one, and a
# proto's candidates from both roles are ranked nearest role first.

plan 6;

role Base {
    token TOP { <x> }
    token x { 'b' }
}
role Lang does Base {
    token x { 'l' }
}

grammar G2 does Lang {}
ok G2.parse('l'), 'a composed role overrides the rule of the role it does';
nok G2.parse('b'), 'the overridden rule is not reached';

grammar G3 { token TOP { <x> } }
ok (G3 but Lang).parse('l'), 'a mixed-in role overrides the rule of the role it does';
nok (G3 but Lang).parse('b'), 'the mixin does not reach the overridden rule';

role PBase {
    token TOP { <w> }
    proto token w {*}
    token w:sym<general> { $<g>=[\w+] }
}
role PLang does PBase {
    token w:sym<lang> { $<l>=[\w+] }
}
grammar G4 does PLang {}
my $m = G4.parse('abc');
ok $m, 'candidates from both roles take part';
is $m<w>.keys.join(','), 'l', 'an equal-length tie goes to the nearer role';
