use Test;

# An array of a set size refuses to grow and has no element outside it,
# whichever name or thread asks.

plan 22;

my $fixed = X::IllegalOnFixedDimensionArray;
{
    my @a[3] = 3, 1, 2;
    my @b := @a;
    throws-like { @b.push(1) }, $fixed, 'push through a bound name';
    throws-like { push @b, 1 }, $fixed, 'push as a sub';
    my $c = @a;
    throws-like { $c.push(1) }, $fixed, 'push through a scalar';
    is @a.elems, 3, 'the length stays';
}
{
    my @a[2;*];
    my @b := @a;
    throws-like { @b.push(1) }, $fixed, 'an array whose first dimension is set';
}
{
    my @a[3] = 3, 1, 2;
    my @b := @a;
    throws-like { await start { @a.push(1) } }, $fixed, 'push from a thread';
    throws-like { await start { @b.push(1) } }, $fixed, '... through a bound name';
    throws-like { @b.append(1) }, $fixed, 'append once a thread has run';
    is-deeply @a.List, (3, 1, 2), 'the elements stay';
    await start { @a[1] = 7 };
    is @a[1], 7, 'a thread may store into an element';
}
{
    my @a := (3, 1, 2);
    throws-like { await start { @a.push(1) } }, X::Immutable, 'a List refuses a push from a thread';
    my @b := @a;
    throws-like { @b.push(1) }, X::Immutable, '... and through a bound name';
    throws-like { push @b, 1 }, X::Immutable, '... with the sub too';
    is-deeply @a, (3, 1, 2), '... so it stays';
}
{
    my @a[3] = 3, 1, 2;
    my @b := @a;
    sub rw($x is rw) { $x = 5 }
    sub raw($x is raw) { 1 }
    my $outside = /'out of range'/;
    throws-like { rw(@a[5]) }, Exception, 'an `is rw` argument outside', message => $outside;
    throws-like { raw(@a[5]) }, Exception, 'an `is raw` argument outside', message => $outside;
    throws-like { rw(@b[7]) }, Exception, '... through a bound name', message => $outside;
    rw(@a[2]);
    is @a[2], 5, 'an element inside is written';
    rw(@a[*-1]);
    is @a.elems, 3, 'an index from the end';
}
{
    my @a[3];
    throws-like { @a[5].push(1) }, Exception, 'autovivification outside', message => /'out of range'/;
    throws-like { @a[5][1] = 1 }, Exception, 'a nested store outside', message => /'out of range'/;
    @a[2][1] = 1;
    is @a[2][1], 1, 'a nested store inside';
}
