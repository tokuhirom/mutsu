use Test;

# The error of candidates that tie (#24736).

plan 9;

multi infix:<zz>(Int $a, $b) { 1 }
multi infix:<zz>($a, Int $b) { 2 }
my ($x, $y) = 1, 2;
throws-like { $x zz $y }, X::Multi::Ambiguous, message => /'infix:<zz>(Int, Int)'/,
    'an operator whose candidates tie';
my ($s, $t) = "a", "b";
throws-like { $s zz $t }, X::Multi::NoMatch, 'an operator without a candidate';
is $x zz $t, 1, 'an operator with one candidate';

multi h(Int $a?) { 1 }
multi h(Str $b?) { 2 }
throws-like { h() }, X::Multi::Ambiguous, message => /"'h(...)'"/, 'a call without arguments';

enum E <a b>;
nok b.EXISTS-POS([1, 2]), 'a list is no index of an enum value';
ok a.EXISTS-POS(0), 'an enum value has element 0';

throws-like { <1 0 a>.classify([<p q>]) }, X::Str::Numeric, 'classify by an array with a string that is no number';
is <1 0>.classify([<p q>])<q>, "1", 'and with strings that are';
is (1, 2).tree(&elems), 2, '.tree with a core routine';
