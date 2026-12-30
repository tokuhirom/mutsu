use Test;

# `@b[0] = @a` puts the Array of `@a` into the Scalar of the element. A store
# through that element, under whatever name, replaces what the Scalar holds and
# leaves `@a` alone; a change of the Array itself is seen in both.

plan 48;

sub shares(&store, $name, :$expected = 7) {
    my @a = 1, 2;
    my @b = 4, 5;
    @b[0] = @a;
    store(@b);
    is-deeply @a, [1, 2], "$name leaves the variable alone";
    is-deeply @b[0], $expected, "$name writes the element";
}

sub rw($x is rw) { $x = 7 }
sub raw(\x)      { x = 7 }

shares -> @b { for @b { $_ = 7; last } },                     '`for`';
shares -> @b { for @b <-> $e { $e = 7; last } },              '`for <->`';
shares -> @b { for @b -> $e is rw { $e = 7; last } },         '`for` with `is rw`';
shares -> @b { for @b -> $e is rw, $f { $e = 7 } },           '`for` with two parameters';
shares -> @b { for @b.kv -> $k, $v is rw { $v = 7; last } },  '`.kv`';
shares -> @b { for @b[0, 1] { $_ = 7; last } },               'a slice';
shares -> @b { given @b[0] { $_ = 7 } },                      '`given`';
shares -> @b { my $q := @b[0]; $q = 7 },                      'a bound name';
shares -> @b { rw(@b[0]) },                                   'an `is rw` parameter';
shares -> @b { raw(@b[0]) },                                  'a raw parameter';
shares -> @b { @b.map({ $_ = 7 }).eager },                    '`.map`';
shares -> @b { @b.map(-> $x is rw { $x = 7 }).eager },        '`.map` with `is rw`';
shares -> @b { @b.map({ $_ = .elems + 5 if $_ ~~ Array }).eager }, '`.map` that reads';
shares -> @b { @b>>.=elems }, :expected(2),                   '`>>.=`';
shares -> @b { @b>>.uc; my $q := @b[0]; $q = 7 },             'a bound name after a hyper call';
shares -> @b { for @b.reverse { $_ = 7 if $_ ~~ Array } },    '`.reverse`';

# The same for a hash entry.
{
    my @a = 1, 2;
    my %h;
    %h<x> = @a;
    rw(%h<x>);
    is-deeply @a, [1, 2], 'an entry passed to `is rw` leaves the variable alone';
    is-deeply %h, {x => 7}, 'and is written';
    %h<x> = @a;
    for %h.values { $_ = 8 }
    is-deeply @a, [1, 2], '`.values` leaves the variable alone';
    is-deeply %h, {x => 8}, 'and writes the entry';
}

# A change of the Array is seen on both sides.
{
    my @a = 1, 2;
    my @b;
    @b[0] = @a;
    my $q := @b[0];
    $q.push(3);
    is-deeply @a, [1, 2, 3], '`.push` through a bound name changes the variable';
    @a.push(4);
    is $q.elems, 4, 'and the other way round';
    @a = 7, 8;
    is-deeply $q, [7, 8], 'a list assignment to the variable is seen';
    for @b { .[0] = 9 }
    is-deeply @a, [9, 8], 'an element store through the topic changes the variable';
    @b>>++;
    is-deeply @a, [10, 9], '`>>++` steps the elements of the Array';
}

# A name bound to the element follows a new share.
{
    my @a = 1, 2;
    my @c = 8, 9;
    my @b = 1;
    my $q := @b[0];
    @b[0] = @a;
    is-deeply $q, [1, 2], 'the name sees the Array assigned to the element';
    @b[0] = @c;
    is-deeply $q, [8, 9], 'and the next one';
    $q = 0;
    is-deeply @b, [0], 'a store through the name writes the element';
    is-deeply (@a, @c), ([1, 2], [8, 9]), 'and neither Array';
    my %h = k => 1;
    my $r := %h<k>;
    %h<k> = @a;
    is-deeply $r, [1, 2], 'the same for a hash entry';
    $r = 0;
    is-deeply %h, {k => 0}, 'which is written through the name';
    is-deeply @a, [1, 2], 'and not the Array';
}
