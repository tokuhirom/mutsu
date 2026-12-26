use Test;

# `=:=` of an `our` variable compares its container, not its name or the
# value it holds (#24514).

plan 23;

module M {
    our $a = 3;
    our $b = 4;
    our sub rw-param($x is rw) { $a =:= $x }
    our sub raw-param(\x) { x =:= $a }
    our sub two-variables { $a =:= $b }
    our sub itself { $a =:= $a }
    our sub bound { my $z := $a; $z =:= $a }
}
ok M::rw-param($M::a), 'an is rw parameter given the variable';
ok M::raw-param($M::a), 'a sigilless parameter given the variable';
{
    my $a = 3;
    nok M::rw-param($a), 'an is rw parameter given a lexical of that name';
    nok M::raw-param($a), 'a sigilless parameter given a lexical of that name';
}
nok M::two-variables(), 'two variables of a package';
ok M::itself(), 'a variable and itself';
ok M::bound(), 'a lexical bound to the variable';

our $q = 1;
my $w := $q;
ok $w =:= $q, 'a file-scope variable and its alias';
ok $w =:= $OUR::q, 'the alias and the qualified name';
sub is-q($p is rw) { $p =:= $q }
ok is-q($q), 'a sub given the variable';
ok is-q($w), 'a sub given the alias';
nok is-q(my $t = 1), 'a sub given another variable';
{
    my $q = 1;
    nok is-q($q), 'a sub given a lexical of that name';
    nok $q =:= $OUR::q, 'a lexical of that name and the qualified name';
}

module P {
    our $a = 1;
    sub hidden { my $a = 2; $a =:= $P::a }
    our sub shadow { hidden() }
    our sub seen { $a =:= $P::a }
}
nok P::shadow(), 'a lexical that hides the variable';
ok P::seen(), 'the short and the qualified name';
{
    my $a := $P::a;
    ok $a =:= $P::a, 'a lexical of that name bound to it';
    my $b = $P::a;
    nok $b =:= $P::a, 'a copy';
}

# The same with a lexical the sub closes over.
my $m = 1;
sub is-m($p is rw) { $p =:= $m }
ok is-m($m), 'a sub given its outer lexical';
{
    my $m = 1;
    nok is-m($m), 'a sub given an inner lexical of that name';
}
my $n = 1;
sub changes-n($p is rw) { $n++; $p =:= $n }
ok changes-n($n), 'the same for a variable the sub changes';
{
    my $n = 1;
    nok changes-n($n), 'and for an inner lexical of that name';
}
{
    our $h = 3;
    ok ($_ =:= $h given $h), 'the topic';
}
