use Test;

# ADR-19760: `@a = 1..*` stores into the array itself. The array keeps its
# identity, and its elements still come from the range on demand.
plan 17;

my @a = 1, 2;
my $which = @a.WHICH;
my $alias := @a;
@a = 1..*;
is @a.WHICH, $which, 'the array keeps its identity';
ok @a.WHICH.Str.starts-with('Array|'), 'and is still an Array';
ok $alias =:= @a, 'a binding still sees the same container';
ok @a.is-lazy, 'it is lazy';
is @a[3], 4, 'an index past the reified prefix reifies';
is @a[0..2], (1, 2, 3), 'a slice reifies';
is @a.head(3), (1, 2, 3), 'a method reads the lazy array';
is @a.map(* * 2).head(3), (2, 4, 6), '.map stays lazy';
is (|@a)[^3], (1, 2, 3), 'a slip stays lazy';
is @a.gist, '[...]', '.gist is the lazy placeholder';
my @nested = 5, @a;
is @nested.gist, '[5 [...]]', 'and so is a nested lazy array';

my @b = 1..*;
@b[5] = 0;
is @b[0..6], (1, 2, 3, 4, 5, 0, 7), 'a store past the prefix reifies up to it';
@b[1]++;
is @b[0..2], (1, 3, 3), 'so does an increment';

my @c = 1..*;
@c.shift;
@c.unshift(0);
is @c[0..2], (0, 2, 3), 'shift and unshift edit the front';
throws-like { @c.push(9) }, X::Cannot::Lazy, 'push refuses';

my @d = 1..*;
my @copy = @d;
ok @copy.is-lazy && @copy.WHICH ne @d.WHICH, 'a copy is a new lazy array';

my @seen;
for @d -> $x { last if $x > 3; @seen.push: $x }
is @seen, [1, 2, 3], 'for iterates on demand';
