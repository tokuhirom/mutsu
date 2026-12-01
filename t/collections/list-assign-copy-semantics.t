use Test;

# A list assignment to an `@` variable keeps a fresh temporary list as the
# variable's container (no element-by-element copy), and still copies a list
# another holder can reach. These pin the copy semantics on both sides.

plan 10;

# A source array stays independent of the copy, in both directions.
my @a = 1, 2, 3;
my @b = @a;
@b[0] = 9;
is @a.join(","), "1,2,3", 'writing the copy leaves the source';
@a[1] = 7;
is @b.join(","), "9,2,3", 'writing the source leaves the copy';

# A temporary list from a method call becomes the variable's own container.
for ^3 -> $i {
    my @parts = "x y z".split(" ");
    @parts.push($i);
    is @parts.join(","), "x,y,z,$i", "fresh split result per iteration ($i)";
}

# A chained assignment: both variables are distinct containers.
my @p = my @q = 1, 2;
@q.push(3);
is @p.elems, 2, 'chained assignment copies into the outer variable';
is @q.elems, 3, 'inner variable keeps its own container';

# A List held in a scalar is still copied, not aliased.
my $l = (4, 5, 6);
my @c = |$l;
@c[0] = 0;
is $l.join(","), "4,5,6", 'list in a scalar is not modified through the copy';

# `@x = Nil` still resets to the default element.
my @n = 1, 2;
@n = Nil;
is @n.raku, '[Any]', '@x = Nil';

# Binding still shares the container.
my @src = 1, 2;
my @alias := @src;
@alias.push(3);
is @src.elems, 3, 'a bind shares the container';
