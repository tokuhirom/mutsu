use Test;

# `zip-latest` taps its sources in order: one that is there at once runs to its
# end before the next is tapped (#24311).

plan 5;

sub cold(*@values) { Supply.from-list(@values) }

is-deeply Supply.zip-latest(cold(1, 2), cold(3, 4)).list.map(*.List).List, ((2, 3), (2, 4)),
    'the first source is at its last value';
is-deeply cold(1, 2).zip-latest(cold(3, 4), cold(5)).list.map(*.List).List, ((2, 4, 5),),
    'three sources';
is-deeply Supply.zip-latest(cold(1, 2), cold(3, 4), :with(&[+])).list.List, (5, 6), ':with';
is-deeply Supply.zip-latest(cold(1, 2), cold(3, 4), :initial(0, 0)).list.map(*.List).List,
    ((1, 0), (2, 0), (2, 3), (2, 4)), ':initial';
is-deeply Supply.zip(cold(1, 2, 3), cold(3, 4)).list.map(*.List).List, ((1, 3), (2, 4)),
    'zip pairs them';
