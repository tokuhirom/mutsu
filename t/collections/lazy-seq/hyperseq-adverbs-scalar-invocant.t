use Test;

# `.hyper`/`.race` with adverbs on a list held in a `$` variable batch the
# list's elements: a method call's invocant is the value, not its container.

plan 5;

my $range = ^3;
is-deeply $range.hyper(:4degree).map(* * 2).Array, [0, 2, 4],
    'hyper(:degree) over a $-held Range';
is-deeply $range.race(:4degree, :10batch).map(* * 2).sort.Array, [0, 2, 4],
    'race(:degree, :batch) over a $-held Range';

my $array = [1, 2, 3];
is-deeply $array.hyper(:2batch).map(* * 2).Array, [2, 4, 6],
    'hyper(:batch) over a $-held Array';

my \conf := \(:4degree, :10batch);
my $itr = ^4;
$itr .= hyper(|conf);
is-deeply $itr.map(* + 1).Array, [1, 2, 3, 4], '.= hyper(|capture) keeps the elements';

is-deeply $($array).hyper(:2batch).map(* + 0).Array, [1, 2, 3],
    'an explicitly itemized invocant too';
