# `>>op<<` where an operand is a `.map` Seq, a range or a gather: the numbers
# are produced first, then combined like those of plain lists.
use Test;

plan 20;

my @a = 1, 2, 3;
is-deeply (@a.map(* * 2) <<+>> 1).List, (3, 5, 7), 'Seq and a number';
is-deeply (10 <<->> @a.map(* + 0.5)).List, (8.5, 7.5, 6.5), 'a number and a Seq of Rats';
is-deeply (@a.map(* + 1) <<*>> @a.map(* + 2)).List, (6, 12, 20), 'two Seqs';
is-deeply ((1..3) <<*>> @a.map(*.Num)).List, (1e0, 4e0, 9e0), 'a range and a Seq of Nums';
is-deeply (@a >>/>> @a.map({ 2 })).List, (0.5, 1.0, 1.5), 'an array and a Seq';
is-deeply (@a.map(* + 1) >>+<< (1, 2, 3)).List, (3, 5, 7), 'equal lengths';
throws-like { (@a.map(* + 1) >>+<< (1, 2)).List }, X::HyperOp::NonDWIM, 'lengths that differ';
throws-like { (5 >>+<< @a.map(* + 1)).List }, X::HyperOp::NonDWIM, 'a fixed number and a longer Seq';
is-deeply (@a.map(* + 1) <<+>> (10, 20)).List, (12, 23, 14), 'the shorter side cycles';
is-deeply (@a.map(* + 1) >>+>> (10, *)).List, (12, 13, 14), 'a list that ends in *';
is-deeply (@a.map({ $_ == 2 ?? 'x' !! $_ }) <<~>> 'y').List, ('1y', 'xy', '3y'), 'strings';
is-deeply (@a.map({ ($_, $_ + 1) }) <<+>> 1).List».List, ((2, 3), (3, 4), (4, 5)), 'lists among the elements';
is-deeply (@a.map({ $_ == 2 ?? '7' !! $_ }) <<+>> 1).List, (2, 8, 4), 'a numeric string among numbers';
is-deeply (().map(* + 1) <<+>> 1).List, (), 'an empty Seq';
is-deeply ((gather { take 1; take 2 }) <<+>> 1).List, (2, 3), 'gather';
my $n = 0;
my @r = @a.map({ $n++; $_ }) <<+>> 1;
is $n, 3, 'the block ran once per element';
{
    sub infix:<+>($x, $y) { 'mine' }
    is-deeply (@a.map(* - 0) <<+>> 1).List, ('mine' xx 3).List, 'a user operator';
}
sub joined($x, $y) { "$x-$y" }
is-deeply (@a.map(* + 0) <<[&joined]>> 1).List, ('1-1', '2-1', '3-1'), 'a sub as the operator, Seq on the left';
is-deeply (1 <<[&joined]>> @a.map(* + 0)).List, ('1-1', '1-2', '1-3'), 'Seq on the right';
is-deeply ((gather { take 1; take 2 }) <<[&joined]>> (3, 4)).List, ('1-3', '2-4'), 'gather and a sub';
