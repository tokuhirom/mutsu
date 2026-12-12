use Test;

# A multi-dim subscript on an object whose class (or punned role) declares its
# own `AT-POS` goes through it: `r[1;2]` is `r.AT-POS(1, 2)`, and a slice
# dimension expands against the selected axis. Such an instance used to reach
# the container walker, which read it as one opaque element (`Nil`), so every
# `df[i;j]` of Dan's `DataFrame` was `Nil` (#21477).

plan 8;

role R does Positional does Iterable {
    has @.data;
    method AT-POS($p, $q?) { $q.defined ?? @!data[$p][$q] !! @!data[$p] }
    method elems { @!data.elems }
    method iterator { @!data.iterator }
}
my \r = R.new(data => [[0, 1, 2], [3, 4, 5]]);
is r[1;2], 5, 'a punned role: both indices reach AT-POS';
is r[*;1].List, (1, 4), 'a Whatever first dimension walks the rows';
is r[0;*].List, (0, 1, 2), 'a Whatever second dimension walks the selected row';
is r[0..1;0].List, (0, 3), 'a range dimension selects each row';

class C does Positional {
    has @.data;
    method AT-POS($p, $q?) { $q.defined ?? @!data[$p][$q] !! @!data[$p] }
    method elems { @!data.elems }
}
my $c = C.new(data => [[0, 1, 2], [3, 4, 5]]);
is $c[1;2], 5, 'a class: both indices reach AT-POS';
is $c[*;2].List, (2, 5), 'a class: a Whatever dimension walks the rows';
is $c[1], [3, 4, 5], 'a single index still reaches AT-POS';

my @a = [0, 1], [2, 3];
is @a[1;0], 2, 'an ordinary array keeps its own multi-dim read';
