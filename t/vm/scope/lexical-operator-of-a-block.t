use Test;

# An operator routine a block declares with `my sub` replaces the built-in
# operator for the code written in the block only: a routine written outside
# keeps the built-in, also when the block calls it (#24132).

plan 24;

sub cat-outside($a, $b) { $a ~ $b }
sub add-outside($a, $b) { $a + $b }
sub sum-outside(@a) { [+] @a }
sub eq-outside($a, $b) { $a == $b }
sub at-outside($a) { $a[0] }
class Adder { method add($a, $b) { $a + $b } }

{
    my sub infix:<~>($x, $y) { 'mine' }
    is 1 ~ 2, 'mine', 'the block uses its own ~';
    is cat-outside(1, 2), '12', 'a sub outside keeps the built-in ~';
}
is cat-outside(1, 2), '12', 'and after the block';

{
    my sub infix:<+>($x, $y) { 'plus' }
    is 1 + 2, 'plus', 'the block uses its own +';
    is add-outside(1, 2), 3, 'a sub outside keeps the built-in +';
    is Adder.add(1, 2), 3, 'so does a method';
    is sum-outside([1, 2]), 3, 'and a reduction in a sub outside';
    is (1, 2).map({ $_ + 1 }).join(' '), 'plus plus', 'a callback written in the block uses it';
}

{
    my sub infix:<==>($x, $y) { 'eq' }
    is (1 == 2), 'eq', 'the block uses its own ==';
    nok eq-outside(1, 2), 'a sub outside keeps the built-in ==';
}

{
    my sub postcircumfix:<[ ]>($x, $y) { 'elem' }
    is [1, 2][0], 'elem', 'the block uses its own [ ]';
    is at-outside([1, 2]), 1, 'a sub outside keeps the built-in [ ]';
}

my $closure;
{
    my sub infix:<+>($x, $y) { 'plus' }
    $closure = { 1 + 2 };
}
is $closure(), 'plus', 'a closure keeps the operator of its block';

sub own-operator { my sub infix:<+>($x, $y) { 'plus' }; (1 + 2, add-outside(1, 2)) }
is-deeply own-operator().List, ('plus', 3), 'a routine body is such a block too';

sub branch($own) {
    if $own { my sub infix:<+>($x, $y) { 'plus' }; (1 + 2, add-outside(1, 2)) }
    else { (1 + 2, add-outside(1, 2)) }
}
is-deeply branch(True).List, ('plus', 3), 'so is an if branch that yields the value';
is-deeply branch(False).List, (3, 3), 'its else branch does not see the operator';

# Reductions over a routine of the block call it, whatever the element count.
{
    my sub infix:<+>($a, $b) { "($a.$b)" }
    is ([+] 1, 2, 3), '((1.2).3)', 'a reduction folds with the routine';
    dies-ok { [+] 5 }, 'one element calls it with one argument';
    dies-ok { [+] () }, 'no element calls it with none';
    is ([Z+] (1, 2), (3, 4)).join(' '), '(1.3) (2.4)', '[Z+]';
    is ([X+] (1, 2), (3, 4)).join(' '), '(1.3) (1.4) (2.3) (2.4)', '[X+]';
}
{
    my sub infix:<eq>($a, $b) { False }
    is-deeply ([eq] ()), True, 'a chain of no comparisons holds';
    is-deeply ([eq] 1, 1), False, 'and one of two asks the routine';
}
is ([+] 5), 5, 'outside the block the reduction is the core one';
