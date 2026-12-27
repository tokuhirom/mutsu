use Test;

# What a typed (`my int @a`), a shaped (`my @a[2;2]`) and a buffer-backed array
# answer, and what they refuse (#24899).

plan 9;

subtest 'a multi-dimensional array is read by its leaves' => {
    plan 11;
    my @a[2;2] = (1, 2), (3, 4);
    is-deeply @a.hash, %( 1 => 2, 3 => 4 ), '.hash';
    is-deeply @a.Hash, %( 1 => 2, 3 => 4 ), '.Hash';
    is-deeply hash(@a), %( 1 => 2, 3 => 4 ), 'hash()';
    is-deeply Hash.new(@a), %( 1 => 2, 3 => 4 ), 'Hash.new';
    my %h = @a;
    is-deeply %h, %( 1 => 2, 3 => 4 ), 'assignment to a hash';
    my ($x, @rest) = @a;
    is-deeply ($x, @rest), (1, [2, 3, 4]), 'a list declaration';
    my ($p, $q);
    ($p, $q) = @a;
    is-deeply ($p, $q), (1, 2), 'a list assignment';
    is-deeply @a.deepmap(* + 1), (2, 3, 4, 5), '.deepmap';
    is-deeply @a.nodemap(* + 1), (2, 3, 4, 5), '.nodemap';
    is-deeply @a.Supply.list, (1, 2, 3, 4), '.Supply';
    my @b = 0;
    @b.append(@a);
    is-deeply @b, [0, 1, 2, 3, 4], '.append';
}

subtest 'writing through a loop' => {
    plan 5;
    my @a[2;2] = (1, 2), (3, 4);
    $_ *= 2 for @a;
    is @a.raku, 'Array.new(:shape(2, 2), [2, 4], [6, 8])', 'the leaves of two dimensions';
    my int @n[3] = 1, 2, 3;
    .++ for @n;
    is @n.join(' '), '2 3 4', 'a shaped native array';
    throws-like { for @n { $_ = 'x' } }, Exception,
        message => /'cannot unbox to a native integer'/, 'a refused value';
    my @b := Buf.new(1, 2, 3);
    $_ *= 2 for @b;
    is-deeply @b.list, (2, 4, 6), 'a buffer bound to an array';
    for @b -> $x is rw { $x = 7 }
    is-deeply @b.list, (7, 7, 7), 'an rw parameter';
}

subtest 'the number of indices' => {
    plan 6;
    my @a[2;2] = (1, 2), (3, 4);
    throws-like { @a[0] = 5 }, X::NotEnoughDimensions, 'a store with too few';
    my int @n[2;2] = (1, 2), (3, 4);
    throws-like { @n[0;0;0] }, X::TooManyDimensions, 'a native read with too many';
    my @s[3] = 1, 2, 3;
    throws-like { @s.AT-POS(9) }, Exception, message => /"Index 9 for dimension 1 out of range"/, '.AT-POS past the end';
    throws-like { @s.AT-POS(-1) }, Exception, message => /"Index -1 for dimension 1 out of range"/, '.AT-POS before the start';
    is @s.AT-POS(1), 2, '.AT-POS inside';
    is @a[1;0], 3, 'a read of a leaf';
}

subtest 'hyper operators' => {
    plan 7;
    my uint8 @u = 255, 3;
    @u>>++;
    is @u.join(' '), '0 4', '>>++ wraps';
    my $ = ++«@u;
    is @u.join(' '), '1 5', '++« keeps the type';
    my int8 @i = 127, -128;
    @i>>++;
    @i>>--;
    is @i.join(' '), '127 -128', '>>-- wraps back';
    my @s[3] = 1, 2, 3;
    @s>>++;
    is @s.raku, 'Array.new(:shape(3,), [2, 3, 4])', '>>++ keeps the shape';
    is-deeply @s>>.succ, (3, 4, 5), 'a shaped array gives a List';
    my int @n = 1, 2;
    is @n>>.succ.raku, 'array[int].new(2, 3)', 'a native array gives one';
    is-deeply @n>>.Str, ('1', '2'), 'or a List when the results do not fit';
}

subtest 'methods that keep the type' => {
    plan 8;
    my int @n[3] = 1, 2, 3;
    is @n.reverse.raku, 'array[int].new(:shape(3,), [3, 2, 1])', '.reverse';
    is @n.rotate.raku, 'array[int].new(:shape(3,), [2, 3, 1])', '.rotate';
    is @n.unique.raku, 'array[int].new(1, 2, 3)', '.unique';
    is @n.sort.raku, '(1, 2, 3).Seq', '.sort';
    my Int @t = 1, 2;
    is @t.duckmap(-> Int $x { $x + 1 }).raku, 'Array[Int].new(2, 3)', '.duckmap of a typed array';
    my int @p = 1, 2;
    is-deeply @p.duckmap(-> Int $x { $x + 1 }), (2, 3), '.duckmap of a native array';
    my @s[2] = 1, 2;
    is @s.duckmap(-> Int $x { $x + 1 }).raku, 'Array.new(:shape(2,), [2, 3])', '.duckmap of a shaped array';
    is-deeply @s.deepmap(* + 1), (2, 3), '.deepmap of a shaped array';
}

subtest 'a buffer has one dimension' => {
    plan 5;
    my $b = Buf.new(1, 2, 3);
    is $b[1;0], 2, 'index 0 of an element';
    is-deeply $b[*;0], (1, 2, 3), 'of every element';
    ok $b[1;0]:exists, 'it exists';
    ok !($b[1;1]:exists), 'index 1 does not';
    is-deeply $b.Supply.list, (1, 2, 3), '.Supply';
}

subtest 'a native slot' => {
    plan 2;
    my int @n = 1, 2;
    my $slot := @n[0];
    throws-like { $slot = 'x' }, Exception,
        message => /'cannot unbox to a native integer'/, 'refuses another type';
    is @n[0], 1, 'and keeps its value';
}

subtest 'an element that is no list is its own element 0' => {
    plan 3;
    my @a = 1, 2;
    ok @a.EXISTS-POS(1, 0), 'index 0';
    ok !@a.EXISTS-POS(1, 1), 'index 1';
    ok !@a.EXISTS-POS(5, 0), 'a missing element';
}

subtest '.pairup' => {
    plan 2;
    my $k = 'k';
    my $v = 1;
    my $pair = ($k, $v).pairup.head;
    $k = 'z';
    is $pair.key, 'k', 'the key is a value';
    $v = 2;
    is $pair.value, 2, 'the value is a container';
}
