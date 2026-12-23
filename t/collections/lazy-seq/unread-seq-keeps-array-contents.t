use Test;

# An unread Seq over an Array goes on with the elements the array held when it
# is assigned wholesale, as the assignment gives rakudo's array new storage;
# element stores, `push` and the like are seen (#23201).

plan 37;

# Assign after making the Seq, then read it.
sub after(&make) { my @f = 1, 2, 3; my $q = make(@f); @f = 7, 8; $q.List }

is-deeply after({ @^f.map({ $_ * 10 }) }), (10, 20, 30), '.map';
is-deeply after({ @^f.grep({ $_ > 1 }) }), (2, 3), '.grep';
is-deeply after({ @^f.grep(* > 1, :k) }), (1, 2), '.grep(:k)';
is-deeply after({ @^f.map(* + 1).map(* + 1) }), (3, 4, 5), 'a chained .map';
is-deeply after({ @^f.map(-> $a, $b = 'x' { "$a$b" }) }), ('12', '3x'), 'a .map taking two';
is-deeply after({ grep({ $_ > 1 }, @^f) }), (2, 3), 'the grep sub';
is-deeply after({ @^f.kv }), (0, 1, 1, 2, 2, 3), '.kv';
is-deeply after({ @^f.pairs }).map(*.value).List, (1, 2, 3), '.pairs';
is-deeply after({ @^f.rotor(1) }), ((1,), (2,), (3,)), '.rotor';
is-deeply after({ @^f.batch(2) }), ((1, 2), (3,)), '.batch';
is-deeply after({ @^f.flat }), (1, 2, 3), '.flat';
is-deeply after({ @^f.Seq }), (1, 2, 3), '.Seq';
is-deeply after({ @^f.map(* + 1).cache }), (2, 3, 4), '.map.cache';

# Other ways to replace the contents.
sub changed(&change) { my @f = 1, 2, 3; my $q = @f.map(* + 1); change(@f); $q.List }
is-deeply changed({ @^f = () }), (2, 3, 4), 'assigning an empty list';
is-deeply changed({ @^f = @^f.map(* + 5) }), (2, 3, 4), 'assigning from itself';
is-deeply changed({ @^f .= reverse }), (2, 3, 4), '.=';
is-deeply changed({ undefine @^f }), (2, 3, 4), 'undefine';
is-deeply changed({ @^f.splice }), (2, 3, 4), '.splice';
is-deeply changed({ @^f.splice(0) }), (2, 3, 4), '.splice(0)';
is-deeply changed({ @^f.push(4) }), (2, 3, 4, 5), '.push is seen';
is-deeply changed({ @^f[1] = 9 }), (2, 10, 4), 'an element store is seen';
is-deeply changed({ @^f[*] = 7, 8, 9 }), (8, 9, 10), 'a slice store is seen';
is-deeply changed({ @^f.splice(0, 1) }), (3, 4), '.splice of a part is seen';

# A Seq read in part.
{
    my @f = 1, 2, 3;
    my $i = @f.map(* + 1).iterator;
    is $i.pull-one, 2, 'an iterator before the assignment';
    @f = 7, 8;
    is $i.pull-one, 3, '... goes on after it';
    my $q = (@f = 1, 2, 3).map(* + 1);
    is $q[0], 2, 'an element before the assignment';
    @f = 7, 8;
    is-deeply $q.List, (2, 3, 4), '... and the whole Seq after it';
}

# A loop whose body assigns.
sub looped(&make) { my @f = 1, 2, 3; my @r; for make(@f) { @f = 7, 8 unless @r; @r.push($_) }; @r }
is-deeply looped({ @^f.map(* + 1) }), [2, 3, 4], 'for over .map';
is-deeply looped({ @^f.map(* + 1).map(* + 1) }), [3, 4, 5], 'for over a chained .map';
is-deeply looped({ @^f.grep(* > 1) }), [2, 3], 'for over .grep';
is-deeply looped({ @^f.kv }), [0, 1, 1, 2, 2, 3], 'for over .kv';
{
    my @f = 1, 2, 3;
    my @r;
    for @f { undefine @f unless @r; @r.push($_) }
    is-deeply @r, [1, 2, 3], 'for over an array that is undefined';
}

# A native array is refilled in place, in rakudo too.
{
    my int @n = 1, 2, 3;
    my $q = @n.map(* + 1);
    @n = 7, 8;
    is-deeply $q.List, (8, 9), 'a native array';
}

# The Seq holds on to the old contents only.
{
    my @f = 1, 2, 3;
    my $a = @f.map(* + 1);
    @f = 4, 5;
    my $b = @f.map(* + 1);
    @f = 6;
    is-deeply $a.List, (2, 3, 4), 'the first of two Seqs';
    is-deeply $b.List, (5, 6), 'the second';
    is-deeply @f, [6], 'the array';
    my $writes = @f.map({ $_++ });
    @f = 1, 2;
    $writes.sink;
    is-deeply @f, [1, 2], 'writes of a callback reach the old elements';
}
