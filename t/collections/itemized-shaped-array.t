use Test;

# A shaped array in a `$` container is one item, as any other Array is.

plan 29;

my @a[3] = 1, 2, 3;
my $x = @a;

is $x.raku, 'Array.new(:shape(3,), [1, 2, 3]).item', '.raku of a $ variable';
is $(@a).raku, 'Array.new(:shape(3,), [1, 2, 3]).item', 'of $(...)';
is @a.item.raku, 'Array.new(:shape(3,), [1, 2, 3]).item', 'of .item';
is @a.raku, 'Array.new(:shape(3,), [1, 2, 3])', 'the array itself is no item';
is $x<>.raku, 'Array.new(:shape(3,), [1, 2, 3])', '<> takes it out';
is [$x,].raku, '[Array.new(:shape(3,), [1, 2, 3]),]', 'an array element shows no container';
is { a => $x }.raku, '{:a(Array.new(:shape(3,), [1, 2, 3]).item)}', 'a hash value does';

is [@a.item].elems, 1, '[@a.item] keeps the array whole';
is [$x].elems, 1, 'and so does [$x]';
is [@a].elems, 3, '[@a] takes the elements';
my @b = $x;
is @b.elems, 1, 'a list assignment of the item';
is flat($x, 4).elems, 2, 'flat keeps the item';
is (1, |$x).elems, 4, 'a slip takes the elements';
my $times = 0;
$times++ for $x;
is $times, 1, 'for runs once';
is $x.map(* + 1), (2, 3, 4), '.map runs over the elements';

is $x.elems, 3, '.elems';
is-deeply $x.shape, (3,), '.shape';
$x[1] = 8;
is @a[1], 8, 'a store goes to the array';
throws-like { $x[5] = 1 }, Exception, message => /'out of range'/, 'a store past the end is refused';
throws-like { $x.push(4) }, X::IllegalOnFixedDimensionArray, '.push is refused';
sub shape-of(@p) { @p.shape }
is-deeply shape-of($x), (3,), 'an @ parameter takes it';

my int @n[2] = 1, 2;
is $(@n).raku, 'array[int].new(:shape(2,), [1, 2]).item', 'a native one';
is [$(@n),].raku, '[array[int].new(:shape(2,), [1, 2]),]', 'which an array element shows bare';
is ($(@n), 1).raku, '(array[int].new(:shape(2,), [1, 2]).item, 1)', 'and a list element does not';
my Int @t[2] = 1, 2;
is $(@t).raku, 'Array[Int].new(:shape(2,), [1, 2]).item', 'a typed one';
my @m[2;2] = (1, 2), (3, 4);
my $m = @m;
is $m.raku ~ $m[1;1], 'Array.new(:shape(2, 2), [1, 2], [3, 4]).item4', 'two dimensions';
my $row = @m[1];
is $row.raku, 'Array.new(:shape(2,), [3, 4])', 'a row of it is a view, which shows no container';
my Int @i[2;2] = (1, 2), (3, 4);
my $typed-row = @i[1];
is $typed-row.raku, 'Array[Int].new(:shape(2,), [3, 4])', 'nor does a row of a typed one';
is [$row].elems, 1, 'the row is one item';
