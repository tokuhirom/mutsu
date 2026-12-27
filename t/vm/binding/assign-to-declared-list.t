use Test;

# `(my ($x, $y)) = LIST` declares the variables and assigns to them (#25116).

plan 14;

(my ($a, $b)) = 1, 2;
is-deeply [$a, $b], [1, 2], 'two scalars';
(my Int ($c, $d)) = 3, 4;
is-deeply [$c, $d], [3, 4], 'typed ones';
dies-ok { (my Int ($t, $u)) = 'x', 4 }, 'whose type is checked';
(my ($e, @f)) = 1, 2, 3;
is-deeply [$e, @f], [1, [2, 3]], 'an array takes the rest';
(my ($g, %h)) = 1, 'k', 3;
is-deeply %h, %(k => 3), 'and so does a hash';
((my ($i, $j))) = 5, 6;
is $j, 6, 'in more parentheses';
(our ($k, $l)) = 7, 8;
is $OUR::l, 8, 'package variables';
sub counted { (state ($m, $n)) = 9, 10; $m + $n }
is counted(), 19, 'state variables';
(my ($o is default(3), $p)) = Nil, 2;
is $o, 3, 'Nil restores the default';
sub inner { (my ($x, $y)) = @_; "$x-$y" }
is inner(1, 2), '1-2', 'in a routine';
(my ($q, $r)) = 1;
nok $r.defined, 'too few values';
my @all = ((my ($s, $v)) = 1, 2);
is-deeply @all, [1, 2], 'the assignment answers the list';
(my ($w)) = 4, 5;
is $w, 4, 'a list of one';
$w = 6;
is $w, 6, 'which stays writable';
