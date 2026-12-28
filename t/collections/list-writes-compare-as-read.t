use Test;

# The items of a list that a loop writes: `.squish` and `.unique(:with)` compare
# an element as the loop reads it, after the writes to those before it.

plan 51;

{
    my @a = 2, 2, 3;
    .++ for @a.squish;
    is-deeply @a, [3, 3, 3], '.squish compares the element before it as the loop left it';
}
{
    my @a = 2, 2, 3;
    for @a.squish -> $x is rw { $x++ }
    is-deeply @a, [3, 3, 3], 'the same with an is rw parameter';
}
{
    my @a = 3, 1, 2;
    .++ for @a.squish.skip(1);
    is-deeply @a, [3, 2, 2], 'and behind another method';
}
{
    my @a = 1, 1, 2;
    .++ for @a.squish(:as({ $_ }));
    is-deeply @a, [2, 2, 2], ':as answering the element itself';
}
{
    my @a = 2, 2, 3;
    @a.squish.map({ $_++ }).eager;
    is-deeply @a, [3, 3, 3], '.squish.map';
}
{
    my @a = 1, 2, 1;
    .++ for @a.unique(:with(&[==]));
    is-deeply @a, [2, 2, 2], '.unique(:with) compares what the elements hold now';
}
{
    my @a = 2, 2, 3;
    .++ for unique(@a, :with(&[==]));
    is-deeply @a, [3, 3, 3], 'unique(@a, :with) hands out the containers';
}
{
    my @a = 2, 2, 3;
    my @b = @a.squish;
    @b[0] = 5;
    is-deeply @a, [2, 2, 3], 'an array that .squish fills has elements of its own';
    is-deeply @b, [5, 3], 'and holds one of each run';
}
{
    my @a = 2, 2, 3;
    my $s = @a.squish;
    is $s.elems, 2, 'a stored .squish knows its length';
    is-deeply $s.List, (2, 3), 'and can be read again';
}

# Postfix hypers also write one element before pulling the next.
{
    my @a = 2, 2, 3;
    is-deeply (@a.squish>>++), (2, 2), 'hyper increment answers the old values';
    is-deeply @a, [3, 3, 3], 'squish sees each increment before comparing again';
    my @b = 3, 3, 2;
    is-deeply (@b.squish>>--), (3, 3), 'hyper decrement answers the old values';
    is-deeply @b, [2, 2, 2], 'squish sees each decrement';
    my @c = 1, 2;
    my @seen;
    my $s = gather { take-rw @c[0]; @seen.push(@c[0]); take-rw @c[1] };
    is-deeply ($s>>++), (1, 2), 'hyper steps a gather of writable items';
    is-deeply @seen, [2], 'the gather resumes after the write';
    throws-like { $s.list }, X::Seq::Consumed, 'the hyper consumed the Seq';
    my $cached = gather { take-rw @c[0]; take-rw @c[1] };
    is $cached[0], 2, 'read one element before stepping the cached Seq';
    $cached>>++;
    is-deeply $cached.list, (3, 4), 'a cached Seq stays readable and its prefix is stepped once';
}

# Assignment to one element of such a list.
{
    my @a = 2, 2, 3;
    is (@a.squish[1] = 7), 7, 'the assignment answers the value';
    is-deeply @a, [2, 2, 7], '@a.squish[1] = 7 reaches the array';
    throws-like { @a.squish[5] = 7 }, X::Assignment::RO, 'there is no sixth element';
}
{
    my @a = 1, 2;
    @a.sort(-*)[0] = 5;
    is-deeply @a, [1, 2], '.sort by a key hands out copies';
    @a.sort(-*)[0] += 5;
    is-deeply @a, [1, 2], 'for += too';
    @a.sort[0] = 5;
    is-deeply @a, [5, 2], '.sort without one the elements';
}

# .nodemap behind another method
{
    my @a = 1, 2;
    .++ for @a.map({ $_ }).nodemap({ $_ });
    is-deeply @a, [2, 3], '.map.nodemap hands on the containers';
    .++ for @a.reverse.nodemap({ $_ });
    is-deeply @a, [3, 4], '.reverse.nodemap too';
    my %h = a => 1;
    .++ for %h.values.nodemap({ $_ });
    is %h<a>, 2, 'and .values.nodemap of a hash';
}

# A deepmap of a Seq or List answers a List. Its leaves can still be containers.
{
    my @a = 1, 2;
    .++ for @a.map({ $_ }).deepmap({ $_ });
    is-deeply @a, [2, 3], '.map.deepmap passes on the elements';
    @a.reverse.deepmap({ $_ })[0] = 7;
    is-deeply @a, [2, 7], 'a write through a reversed list reaches the right element';
    throws-like { @a.map({ $_ + 1 }).deepmap({ $_ })[0] = 9 }, X::Assignment::RO,
        'a computed leaf is still read-only';
    my @copy = @a.map({ $_ }).deepmap({ $_ });
    @copy[0] = 8;
    is-deeply @a, [2, 7], 'array assignment copies the leaves';
    @a.deepmap({ $_ })[0] = 5;
    is-deeply @a, [2, 7], 'deepmap on an Array creates fresh slots';
    my $u = 1;
    ($u, 2).deepmap({ $_ })[0] = 7;
    is $u, 7, 'deepmap on a List keeps the scalar';
}

# A gather's values are no containers: the store is refused, not dropped.
{
    throws-like { (gather { take 1; take 2; die 'pulled too far' })[0] = 7 },
        X::Assignment::RO, message => 'Cannot modify an immutable Int (1)',
        'a store to an element of a gather is refused, and pulls no further';
    throws-like { (gather { take $_ for 1..* })[3] = 7 }, X::Assignment::RO,
        message => 'Cannot modify an immutable Int (4)', 'of an endless one, too';
    throws-like { (gather { take 1 })[3] = 7 }, X::Assignment::RO, 'and past its end';
    my @a = 1, 2;
    sub first-of { gather { take-rw @a[0] } }
    first-of()[0] = 5;
    is-deeply @a, [5, 2], 'take-rw hands out the container';
    my $x = 1;
    throws-like { (gather { take $x })[0] = 7 }, X::AdHoc,
        message => 'Cannot assign to a readonly variable or a value',
        'a taken scalar is a readonly copy';
    is $x, 1, 'the refused write leaves the original alone';
    throws-like { (gather { take $x + 1 })[0] = 7 }, X::Assignment::RO,
        'a calculated value has no Scalar';
    my $y := 1;
    throws-like { (gather { take $y })[0] = 7 }, X::Assignment::RO,
        'nor does a variable bound to a literal';
}

{
    my @a = 1, 2;
    throws-like { .++ for @a.Slip.skip(1) }, X::Multi::Ambiguous,
        'skip on a Slip with an Int has two competing candidates';
    is-deeply @a, [1, 2], 'dispatch fails before the first write';
    throws-like { @a.Slip.skip(*) }, X::Multi::Ambiguous, 'Whatever is also narrower';
    throws-like { @a.Slip.skip(Int) }, X::Multi::Ambiguous, 'Int matches before coercion';
    throws-like { @a.Slip.skip(True) }, X::Multi::Ambiguous, 'an Int subtype also matches';
    throws-like { @a.Slip.skip(* - 1) }, X::Multi::Ambiguous, 'and a Callable';
    is @a.Slip.skip.join, '2', 'skip with no argument still drops one';
    is @a.Slip.skip("1").join, '2', 'a coercible count is not an Int';
}
