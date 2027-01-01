use Test;
use MONKEY-TYPING;

plan 7;

# A list method that the program adds to Array is called wherever the answer
# goes: an assignment, a loop, an argument of a routine that writes its items.

augment class Array {
    method sort(|)   { 'own sort' }
    method unique(|) { 'own unique' }
    method map(|)    { 'own map' }
}

sub first-of($list) { $list }

my @a = 2, 1;
my $sorted = @a.sort;
is $sorted, 'own sort', 'assigned to a scalar';
my @seen;
@seen.push($_) for @a.unique;
is-deeply @seen, ['own unique'], 'run through by a loop';
is first-of(@a.sort), 'own sort', 'an argument: sort';
is first-of(@a.unique), 'own unique', 'an argument: unique';
is first-of(@a.map({ $_ })), 'own map', 'an argument: map';
is (@a.sort, @a.unique).join(','), 'own sort,own unique', 'the items of a list';
is-deeply (2, 1).sort.List, (1, 2), 'a List keeps the core method';
