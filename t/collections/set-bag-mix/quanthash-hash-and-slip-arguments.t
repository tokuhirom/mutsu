use Test;

# A Set, a Bag or a Mix is one value to the operators and routines that read
# lists; a Hash in a `$` or a Set in `[ ]` is one index, its number of entries.
# The expected values are rakudo's.

plan 64;

my $set = set(7);
my $bag = bag(7, 7);
my $hash = { a => 1 };
my %hash = a => 1;

is-deeply (set(7) X (1, 2)).elems, 2, 'X takes a Set whole';
is-deeply ($set X (1, 2))[0][0], $set, 'and hands it out';
is-deeply cross($bag, (1,))[0][0], $bag, 'so does cross, a Bag';
is-deeply ([X] set(7), (1, 2)).elems, 2, 'and [X]';
is-deeply (set(7) X~ (1, 2)).List, ('71', '72'), 'X~ joins its text';
is-deeply (%hash X (1,))[0][0], (a => 1), 'a bare Hash is its pairs in X';
is-deeply $set.produce(&[+]).List, ($set,), '.produce of a Set';
is-deeply produce(&[+], $set, 2).List, ($set, 3), 'produce with a Set';
is-deeply $bag.reduce(&[+]), 2, '.reduce of a Bag';
is-deeply &[+]($bag), 2, 'a lone operand of &[+] is a number';
is-deeply $set.flat.List, (7 => True,), '.flat of a Set is its pairs';
is-deeply $bag.flat.List, (7 => 2,), '.flat of a Bag';
is-deeply flat($set, 1).List, ($set, 1), 'flat takes a Set whole';

is-deeply minmax($set).min, $set, 'minmax of a Set';
is-deeply minmax(set(7), 9).min, $set, 'minmax of a Set and a number';
is-deeply minmax($hash).max, %hash, 'minmax of a Hash in a $';
is-deeply minmax(%hash).max, (a => 1), 'minmax of a bare Hash';
is-deeply minmax((3, 1, 2).map({ $_ })), 1..3, 'minmax of a lone Seq';
is-deeply (3, 1, 2).Seq.minmax, 1..3, '.minmax of a Seq';
throws-like { minmax((3, 1, 2).Seq, 9) }, X::Range::InvalidArg, 'a Seq is no endpoint';
throws-like { (1, 2).Seq minmax 9 }, X::Range::InvalidArg, 'nor for the operator';

throws-like { hash($set) }, X::Hash::Store::OddNumber, 'hash of a lone Set';
is-deeply hash($set, 9), { '7' => 9 }, 'hash files a Set under its text';
is-deeply hash(1, $set), { '1' => $set }, 'and holds it as a value';

for $set, $bag, Any, v1.2, { ; }, rx/a/, Date.new('2020-01-01') -> $separator {
    throws-like { join($separator, 1, 2) }, X::TypeCheck::Binding::Parameter,
        "a {$separator.^name} is no separator";
}
is join(True, 1, 2), '1True2', 'a Bool is';
is join((3, 4), 1, 2), '13 42', 'and a List';
throws-like { (1, 2).join($set) }, X::TypeCheck::Binding::Parameter, 'nor for .join';
is (1, 2).Seq.join(set(7)), '172', 'a Seq joins with any object';

my $range = 10..12;
is-deeply sum($range, 9), 19..21, 'sum of a Range in a $ shifts it';
is-deeply ($range, 9).sum, 19..21, 'so does .sum';

my @array = 10, 20, 30;
is-deeply @array[$hash], 20, '@a[$hash]';
is-deeply @array[$set], 20, '@a[$set]';
is-deeply @array[set(1, 2)], 30, '@a[set]';
is-deeply @array[$bag], 30, '@a[$bag] counts the total';
is-deeply @array[($hash, 2)], (20, 30), 'in a slice';
is-deeply @array[%()], (), 'an empty bare Hash is an empty slice';
throws-like { @array[%hash] }, X::Multi::NoMatch, 'a Pair is no index';
is-deeply @array[$hash]:exists, True, ':exists';
is-deeply @array[$hash]:p, (1 => 20), ':p of a Hash';
is-deeply @array[$set]:p, ($set => 20), ':p of a Set';
is-deeply @array[$set]:v, 20, ':v';
is-deeply @array[slip(1, 2)]:p, (1 => 20, 2 => 30), 'a Slip is a slice for :p';
is-deeply @array[slip(1, 2)]:exists, (True, True), 'and for :exists';
{
    my @copy = @array;
    @copy[$set] = 5;
    @copy[$hash]++;
    is-deeply @copy, [10, 6, 30], 'stores go to the same element';
    is-deeply @copy[$bag]:delete, 30, ':delete';
    is-deeply @copy, [10, 6], 'removes it';
}
is-deeply (1..5)[$set], 2, 'a Range as the target';
my int @native = 3, 1, 2;
is-deeply @native[$set], 1, 'a native array as the target';

my %scores = a => 1, b => 2;
is-deeply %scores{slip('a', 'b')}:p, (a => 1, b => 2), 'a Slip of keys';
is-deeply %scores{%hash}, (Any,), 'a bare Hash is a slice of its pairs';
my %object{Any};
%object{$hash} = 3;
is-deeply %object{$hash}, 3, 'one in a $ is one key';

is-deeply slip(1, 2).list.^name, 'Slip', '.list of a Slip is the Slip';
is-deeply slip(1, 2).cache.^name, 'Slip', 'and .cache';

nok (3, 1, 2) ~~ @native, 'a List does not match a native array';
nok [3, 1, 2] ~~ @native, 'nor does an Array';
ok @native ~~ (3, 1, 2), 'a native array matches a List';
my int @same = 3, 1, 2;
ok @same ~~ @native, 'and another native array';
