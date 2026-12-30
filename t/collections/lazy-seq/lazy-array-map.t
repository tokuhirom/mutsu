use Test;

# `.map` with a block that answers, or may write, its element, on an array
# whose tail is still unread.

my @inf = 1..Inf;
my $kept = @inf.map({ $_ });
is $kept[2], 3, 'an infinite array';
ok $kept.is-lazy, 'is mapped lazily';
is $kept.head(3), (1, 2, 3), 'and read again';

for ('{ $_ }', { $_ }), ('{ $_; $_ }', { my $x = 1; $_ }), ('*.self', *.self),
    ('-> $x is raw', -> $x is raw { $x }), ('-> $x', -> $x { $x }) -> ($name, &body) {
    my @a = lazy 1..4;
    my $s = @a.map(&body);
    is $s[2], 3, "$name, stored";
    my @b = lazy 1..4;
    is @b.map(&body).eager.elems, 4, "$name, .eager";
    my @c = lazy 1..4;
    my $list := @c.map(&body).List;
    is $list[3], 4, "$name, .List";
}

{
    my @a = lazy 1..4;
    my $s = @a.map({ @a[0] });
    is $s[2], 1, 'a block that reads the array';
}
{
    my @a = lazy 1..4;
    my $s = @a.map({ $_ }).cache;
    is $s[1], 2, '.cache';
}
{
    my @a = lazy 1..4;
    my $s = @a.map({ $_++ }).eager;
    is $s, (1, 2, 3, 4), 'a block that steps its element';
}
{
    my @a = lazy 1..4;
    @a[1];
    my $s = @a.map({ $_ }).eager;
    is $s, (1, 2, 3, 4), 'after some elements were read';
}
{
    my @a = lazy 1..4;
    throws-like { @a.map({ $_ }).cache.elems }, X::Cannot::Lazy, 'no .elems of the lazy result';
}

done-testing;
