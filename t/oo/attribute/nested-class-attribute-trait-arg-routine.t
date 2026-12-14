use Test;

# A class declared inside code: an attribute trait's argument that names a
# routine of the enclosing block or of the class body is that routine when
# the trait handler sees it (#22198, PDF::COS::Tie's `is entry(:&coerce)`).
# Checked against rakudo.

plan 6;

my %seen;
multi sub trait_mod:<is>(Attribute $a, :$entry!) { %seen{$a.name} = $entry }

{
    sub outer-sub($v) { 'outer' }
    class T1 { has $.a is entry(&outer-sub); }
}
is %seen<$!a>.^name, 'Sub', 'a routine of the enclosing block';
is %seen<$!a>(1), 'outer', 'which can be called later';

{ class T2 { sub plain($v) { 7 }; has $.b is entry(plain(1)); } }
is %seen<$!b>, 7, 'a call of a class-body sub';

{ class T3 { our sub osub($v) { 'our' }; has $.c is entry(&osub); } }
is %seen<$!c>(1), 'our', 'an our sub of the class body';

sub go() {
    my role MyRole { }
    class T4 {
        multi sub coerce($v is rw, MyRole) { $v does MyRole }
        has $.d is entry(%(:&coerce));
    }
    my $val = 42;
    %seen<$!d><coerce>($val, MyRole);
    $val;
}
my $coerced = go();
ok $coerced ~~ Int, 'a class-body multi passed in a hash argument runs';
is $coerced.^roles.map(*.^name).grep('MyRole').elems, 1, 'and mixes its role in';
