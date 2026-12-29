use Test;

# Uses of infix operators the program itself introduces, several times from
# one place: operand kinds, multis, `is rw` parameters, chains, junctions,
# errors, and the metaoperators over them.

my \ROUNDS = 3;
plan 33 * ROUNDS + 8;

sub infix:<foo>($a, $b) { "$a-$b" }
multi infix:<pick2>(Int $a, Int $b) { "ints $a $b" }
multi infix:<pick2>(Str $a, Int $b) { "str $a $b" }
multi infix:<pick2>(Int $a, Int $b where * > 100) { "large $b" }
sub infix:<plusd>($a is rw, $b) { $a += $b }
sub infix:<raws>(\a, \b) { a = b; a }
sub infix:<with-default>($a, $b, $c = 5) { $a + $b + $c }
sub infix:<typed>(Int $a, Int $b --> Str) { "t{$a + $b}" }
sub infix:<right2>($a, $b) is assoc<right> { "($a $b)" }
sub infix:<left2>($a, $b) { "($a $b)" }
sub infix:<lst>(*@a) is assoc<list> { @a.join('|') }
sub infix:<cmp3>($a, $b) is assoc<chain> { $a < $b }
sub infix:<⊞>($a, $b) { $a + $b + 0.5 }
sub infix:<tighter>($a, $b) is tighter(&infix:<*>) { $a + $b }
sub infix:<adverbial>($a, $b, :$sep = ',') { "$a$sep$b" }
sub infix:<arrays>(@a, @b) { @a.elems * 10 + @b.elems }
sub infix:<code>(&f, $x) { f($x) }
sub infix:<takes-pair>($a, $b) { $b.^name }
sub infix:<early>($a, $b) { return 'first' if $a; 'second' }
sub infix:<fails>($a, $b) { fail "no $a" }
sub infix:<mujunction>(Mu $a, Mu $b) { $b.^name }

for ^ROUNDS -> $round {
    my $x = 3;
    my $y = 4;
    is (1 foo 2), '1-2', 'literals';
    is ($x foo $y), '3-4', 'variables';
    is ($x foo $y foo 5), '3-4-5', 'several in a row';
    is (1 pick2 2), 'ints 1 2', 'a multi: first candidate';
    is ('a' pick2 2), 'str a 2', 'second candidate';
    is (1 pick2 200), 'large 200', 'a where clause';
    my $n = 1;
    $n plusd 5;
    is $n, 6, '`is rw` parameter';
    my @e = 1, 2;
    @e[1] plusd 10;
    is @e.join(','), '1,12', 'an element';
    my $target = 0;
    $target raws $round;
    is $target, $round, 'a sigilless parameter';
    is (1 with-default 2), 8, 'a defaulted third parameter';
    is (1 typed 2), 't3', 'types';
    is (1 right2 2 right2 3), '(1 (2 3))', 'right associative';
    is (1 left2 2 left2 3), '((1 2) 3)', 'left associative';
    is (1 lst 2 lst 3), '1|2|3', 'list associative';
    is (1 lst 2), '1|2', 'and with two operands';
    is (1 cmp3 2 cmp3 3).so, True, 'a chain';
    is (1 cmp3 2 cmp3 1).so, False, 'a false chain';
    is (1 cmp3 2), True, 'a chain of two';
    is (1 ⊞ 2), 3.5, 'a symbol';
    is (2 * 1 tighter 2), 6, 'a precedence trait';
    is (1 adverbial 2 :sep<;>), '1;2', 'an adverb';
    is (1 adverbial 2), '1,2', 'and without it';
    my @a = 1, 2;
    is (@a arrays (1, 2, 3)), 23, 'array operands';
    is ({ $_ * 2 } code 4), 8, 'a block operand';
    my $pair = a => 1;
    is (1 takes-pair $pair), 'Pair', 'a Pair in a variable is an operand';
    is (1 takes-pair (a => 1)), 'Pair', 'a Pair literal is an operand';
    is (1 early 2) ~ (0 early 2), 'firstsecond', 'an early return';
    is (1 foo any(2, 3)).^name, 'Junction', 'a junction is threaded';
    is (1 mujunction any(2, 3)), 'Junction', 'or taken whole';
    nok (7 fails 2).defined, 'a Failure is returned';
    is ((1, 2) Zfoo (3, 4)).join(' '), '1-3 2-4', 'zip';
    is (1 Rfoo 2), '2-1', 'reversed';
    is ([foo] 1, 2, 3), '1-2-3', 'reduction';
}

{
    my $s = 'x';
    throws-like { $s typed 2 }, X::TypeCheck::Binding::Parameter, 'a wrong operand type';
    throws-like { 'x' typed 2 }, X::TypeCheck::Binding::Parameter, 'also as a literal, at run time';
    throws-like { 'x' pick2 'y' }, X::Multi::NoMatch, 'no candidate';
}
{
    sub infix:<foo>($a, $b) { "inner $a $b" }
    is (1 foo 2), 'inner 1 2', 'a nested declaration';
    is (^3).map({ $_ foo 1 }).join(' '), 'inner 0 1 inner 1 1 inner 2 1', 'read in a closure';
}
is (1 foo 2), '1-2', 'the outer one after it';
{
    my &infix:<bound> = -> $a, $b { $a ~ '+' ~ $b };
    is (1 bound 2), '1+2', 'a code variable';
}
my $curried = * foo 9;
is $curried(1), '1-9', 'a WhateverCode';
