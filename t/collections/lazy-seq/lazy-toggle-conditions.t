use Test;

# `.toggle` asks its conditions as its elements are read.

plan 10;

my @seen;
my $toggled = (1, 2, 3, 4).toggle({ @seen.push($_); $_ < 3 });
is @seen.elems, 0, 'no condition is asked at the call';
my $iterator = $toggled.iterator;
is $iterator.pull-one, 1, 'the first element';
is-deeply @seen.List, (1,), 'one element read, one asked';
is $iterator.pull-one, 2, 'the second element';
ok $iterator.pull-one =:= IterationEnd, 'and the end';
is-deeply @seen.List, (1, 2, 3), 'nothing is asked after the last condition turned it off';

is-deeply (1..10).toggle(* < 3, * > 6).List, (1, 2, 7, 8, 9, 10), 'two conditions';
is-deeply (1..4).toggle(* > 2, :off).List, (3, 4), 'starting off';

# One `.toggle` over the elements of another.
is-deeply (1..10).toggle(* < 8).toggle(:off, * > 5).List, (6, 7), 'two stages';
{
    my $asked = 0;
    my $s := (1..5).toggle({ $asked++; $_ < 4 }).toggle({ $_ < 3 });
    $s[0];
    is $asked, 1, 'both read one element at a time';
}
