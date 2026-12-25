use Test;

# A List made by `.map(...).List` has not read its elements yet. Whoever takes
# its elements one by one has to read them first.
plan 7;

my @a[2;2] = (^2).map({ (^2).map({ $_ + 1 }).List });
is-deeply @a.values.List, (1, 2, 1, 2), 'rows that are unread Lists';

my int @b[2;2] = (^2).map({ (^2).map({ $_ + 1 }).List });
is-deeply @b.values.List, (1, 2, 1, 2), 'the same into a native shaped array';

my @c[3] = (1, 2, 3).map({ $_ * 2 }).List;
is-deeply @c.values.List, (2, 4, 6), 'one dimension';

@a = (^2).map({ (^2).map({ $_ + 5 }).List }).List;
is-deeply @a.values.List, (5, 6, 5, 6), 'a second assignment';

my ($in, $with) = ((1 .. 5), (0, 1));
my @d = @$in;
is-deeply @d.splice(|$with.map({ $_ }).List), [1], 'splice takes offset and size from a slipped List';
is-deeply @d, [2, 3, 4, 5], '... and removes the element';

my @w = 1, 2;
my @e = 1 .. 5;
@e.splice(|@w.map({ $_ }), <x y>);
is-deeply @e, [1, 'x', 'y', 4, 5], '... also from a slipped Seq of an array';
