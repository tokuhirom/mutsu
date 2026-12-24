use Test;

# The count of .pick, .roll and .grab is coerced to Int, so a list or a range
# stands for its number of elements (#23527).

plan 20;

is <a b c>.pick(1..2).elems, 2, 'List.pick with a range';
is <a b c>.pick(5..9).elems, 3, 'a longer range picks everything';
is <a b c>.pick(2..1).elems, 0, 'an empty range picks nothing';
is <a b c>.pick(0^..^2).elems, 1, 'excluded ends do not count';
is <a b c>.pick("1".."2").elems, 2, 'a range of strings';
is <a b c>.pick((7, 8)).elems, 2, 'a list';
is <a b c>.pick([1],).elems, 1, 'an array';
is <a b c>.pick(1..*).elems, 3, 'an endless range';
is <a b c>.roll(5..9).elems, 5, 'List.roll';
is (1..5).pick(1..2).elems, 2, 'Range.pick';
is {a => 1, b => 2}.pick(1..2).elems, 2, 'Hash.pick';
is bag(<a a b>).pick(1..2).elems, 2, 'Bag.pick';
is bag(<a a b>).pick(*..*).elems, 3, 'Bag.pick of *..*';
is bag(<a a b>).roll(3..9).elems, 7, 'Bag.roll';
is set(<a b c>).pick(1..2).elems, 2, 'Set.pick';
is mix(<a b c>).roll(3..9).elems, 7, 'Mix.roll';
is bag(<a a b>).pickpairs(1..2).elems, 2, 'Bag.pickpairs';
is <a a b>.BagHash.grab(1..2).elems, 2, 'BagHash.grab';
is <a b c>.SetHash.grab(5..9).elems, 3, 'SetHash.grab';
my @a = <a b c>;
@a.grab(1..2);
is @a.elems, 1, 'Array.grab';
