use Test;

# How a core list routine reads one list or Range held in a `$` variable
# (#23701).

plan 36;

my $r = 1..4;
my $l = (3, 1, 1);
my $a = [2, 5];

# Routines that see through the container.
is sum($r), 10, 'sum of a Range in a variable';
is sum((1..4).item), 10, 'sum of an itemized Range';
is sum($l), 5, 'sum of a List in a variable';
is-deeply sort($r).List, (1, 2, 3, 4), 'sort of a Range';
is-deeply sort($l).List, (1, 1, 3), 'sort of a List';
is-deeply sort(-*, $r).List, (4, 3, 2, 1), 'sort with a mapper';
is-deeply reverse($r).List, (4, 3, 2, 1), 'reverse of a Range';
is permutations($r).elems, 24, 'permutations of a Range';
is any($r).raku, 'any(1, 2, 3, 4)', 'any of a Range';
is all($r).raku, 'all(1, 2, 3, 4)', 'all of a Range';
is one($r).raku, 'one(1, 2, 3, 4)', 'one of a Range';
is none($r).raku, 'none(1, 2, 3, 4)', 'none of a Range';
is any($l).raku, 'any(3, 1, 1)', 'any of a List';

is-deeply (0, slip($r)).List, (0, 1, 2, 3, 4), 'slip of a Range';
is max(1..4, :by(-*)), 1, 'max of a Range that is not itemized, with :by';

# max and min read a Range, and take any other itemized list as one value.
is max($r), 4, 'max of a Range';
is min($r), 1, 'min of a Range';
is max($r, :by(-*)), 1, 'max of a Range with :by';
is min(:by(-*), $r), 4, 'min of a Range with :by first';
is max((1^..^5).item), 5, 'max of a Range that excludes its ends';
is max($l).raku, '$(3, 1, 1)', 'max of a List is the List';
is min($a).raku, '$[2, 5]', 'min of an Array is the Array';
is max($a, :by(-*)).raku, '$[2, 5]', 'max of an Array with :by';
is max([2, 5]), 5, 'max of an Array that is not itemized';
is max((3, 1)), 3, 'max of a List that is not itemized';

my @nested = [1, 2], [5, 3];
is max(@nested).raku, '$[5, 3]', 'max of an Array of Arrays';
is max(@nested[0]).raku, '$[1, 2]', 'max of an Array element';
is-deeply @nested.map({ sum($_) }).List, (3, 8), 'sum of each element';

# Routines where an itemized list is one element.
is unique($l).elems, 1, 'unique of a List';
is unique($r).elems, 1, 'unique of a Range';
is squish($l).elems, 1, 'squish of a List';
is repeated($l).elems, 0, 'repeated of a List';
is unique($l, :as(*.Str)).elems, 1, 'unique of a List with :as';
is unique((3, 1, 1)).elems, 2, 'unique of a List that is not itemized';
is classify({ .elems }, $l).keys, '3', 'classify of a List';
is categorize({ .elems }, $a).keys, '2', 'categorize of an Array';
