use v6;
use Test;

# An Array in a `$` is one index, the number of its elements, as a List is:
# for a read, a store, `:exists`, `:delete`, `++` and a bind alike.

plan 11;

my $l = [3, 1, 4, 1];
my @a;
@a[$l] = 101;
is-deeply @a, [Any, Any, Any, Any, 101], 'a store';
is @a[$l], 101, 'a read';
is-deeply (@a[$l]:exists), True, ':exists is one Bool';
@a[$l]++;
is @a[4], 102, '++';
@a[$l]:delete;
is @a.elems, 0, ':delete';

my @b = 1..5;
@b[$[3, 1]] = 8;
is-deeply @b, [1, 2, 8, 4, 5], 'an itemized array written in place';
@b[[3, 1]] = 7, 9;
is-deeply @b, [1, 9, 8, 7, 5], 'a bare one is still a slice';
my @i = 3, 1;
@b[@i] = 0, 0;
is-deeply @b, [1, 0, 8, 0, 5], 'and so is an @ variable';
@b[$[3, 1], 0] = 6, 5;
is-deeply @b, [5, 0, 6, 0, 5], 'in a slice it is one of the indices';
@b[$l] := 7;
is @b[4], 7, 'a bind';

my %h;
%h{$[3, 1]} = 1;
is-deeply %h, {'3 1' => 1}, 'a hash keeps it as one key';
