use v6;
use Test;

# A `multi` of a pure core routine joins a dispatcher that is pure too (#24929).

plan 7;

multi infix:<+>(Str $a, Str $b) { 3 }
multi prefix:<->(Str $a) { 3 }
multi abs(Str $a) { 3 }
multi infix:<zz>(Str $a, Str $b) { 3 }

is &infix:<+>.^name, 'Operator+{is-pure}', 'infix:<+>';
ok &infix:<+>.is-pure, '... has the method';
is &prefix:<->.^name, 'Operator+{is-pure}', 'prefix:<->';
is &abs.^name, 'Sub+{is-pure}', 'abs';
is &infix:<zz>.^name, 'Operator', 'an operator of its own is not pure';
is 'a' + 'b', 3, 'the multi is called';
is 1 + 2, 3, '... and the core one';
