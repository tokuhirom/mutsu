use Test;

plan 52;

# A lazy list as a subscript is read one index at a time, up to the first one
# that names no element.

my @i = lazy 0..1;
{
    my @l = 1, 2, 3;
    @l[lazy 0..1] = 5, 6;
    is-deeply @l, [5, 6, 3], 'a store through a lazy subscript';
    @l[@i] = 7, 8;
    is-deeply @l, [7, 8, 3], 'through an array with lazy elements';
    @l[@i] = 9, 10;
    is-deeply @l, [9, 10, 3], 'which can be used again';
    @l[lazy 1..9] = 4, 5, 6;
    is-deeply @l, [9, 4, 5], 'a store ends with the array';
    @l[lazy 5..6] = 1, 2;
    is-deeply @l, [9, 4, 5], 'a store behind the end stores nothing';
    @l[0..*] = 1, 2, 3, 4;
    is @l.elems, 3, 'as one through an endless Range';
}
{
    my @l = 1, 2, 3;
    is-deeply @l[lazy 0..1], (1, 2), 'a read';
    is-deeply @l[lazy 2..9], (3,), 'a read ends with the array';
    is-deeply @l[lazy 5..9], (), 'and answers nothing behind it';
    my @h; @h[0] = 1; @h[2] = 3;
    is-deeply @h[lazy 0..2], (1,), 'a missing element ends it too';
    is-deeply (1, 2, 3)[lazy 1..9], (2, 3), 'a read of a List';
    is-deeply (1..3)[lazy 1..9], (2, 3), 'of a Range';
    my @endless = 1..*;
    is-deeply @endless[lazy 0..2], (1, 2, 3), 'of an endless array';
}
{
    my @l = 1, 2, 3;
    @l[lazy 0..1]:delete;
    is @l[2], 3, ':delete keeps the others';
    nok @l[0]:exists, 'and removes the first';
    nok @l[1]:exists, 'and the second';
}
{
    my @l = 1, 2, 3;
    $_++ for @l[lazy 0..1];
    is-deeply @l, [2, 3, 3], 'the elements are containers';
    @l[lazy 0..1] »+=» 1;
    is-deeply @l, [3, 4, 3], 'for a hyper assignment too';
    my @m = [1, 2], [3, 4];
    @m[1][lazy 0..1] = 8, 9;
    is-deeply @m, [[1, 2], [8, 9]], 'a nested array';
}

# A key subscript reads all of it.
{
    my %h;
    %h{lazy <a b>} = 1, 2;
    is-deeply %h, { a => 1, b => 2 }, 'a store by lazy keys';
    is-deeply %h{lazy <a b>}, (1, 2), 'a read';
    is %h{lazy <a z>}.elems, 2, 'a missing key does not end it';
    %h{lazy <a c>}:delete;
    is-deeply %h, { b => 2 }, ':delete';
    my @k = lazy <c d>;
    %h{@k} = 3, 4;
    is-deeply %h, { b => 2, c => 3, d => 4 }, 'an array with lazy elements';
    is-deeply %h{@k}, (3, 4), 'which can be read again';
    my %d;
    %d<x>{lazy <a b>} = 1, 2;
    is-deeply %d, { x => { a => 1, b => 2 } }, 'a nested hash';
}

# An undefined variable has no element.
{
    my $v;
    is-deeply $v[lazy 0..1], (), 'a read of an undefined variable';
    is-deeply ($v[lazy 0..1]:exists), (), ':exists of one';
    $v[lazy 0..1] = 1, 2;
    nok $v.defined, 'a store that names nothing leaves it undefined';
    my $w;
    $w{lazy <a b>} = 1, 2;
    is-deeply $w, { a => 1, b => 2 }, 'a store by keys makes a hash';
}

# The attribute behind an accessor.
{
    class O { has @.l is rw; has %.h is rw }
    my $o = O.new(l => [1, 2, 3]);
    $o.l[lazy 0..1] = 5, 6;
    is-deeply $o.l, [5, 6, 3], 'an array attribute';
    $o.h{lazy <a b>} = 1, 2;
    is-deeply $o.h, { a => 1, b => 2 }, 'a hash attribute';
}

# Only as many indices are produced as are read.
{
    my @l = 1, 2, 3;
    my $made = 0;
    my @n = lazy (^10).map({ $made++; $_ });
    @l[@n] = 4, 5, 6;
    is-deeply @l, [4, 5, 6], 'a store through a lazy map';
    ok $made < 10, 'does not run it to its end';
    my @g = lazy gather { take 0; take 2; die 'too far' if False };
    is-deeply @l[@g], (4, 6), 'a lazy gather';
}

# Several statements in a row, as a loop runs them.
for ^3 -> $n {
    my @l = 0 xx 3;
    @l[lazy 0..1] = $n, $n;
    is-deeply @l, [$n, $n, 0], "round $n of a loop";
    my %h;
    %h{lazy <a b>} = $n, $n;
    is-deeply %h, { a => $n, b => $n }, "round $n, by keys";
}

# What is no lazy list is read as before.
{
    my @l = 1, 2, 3;
    @l[0, 4] = 5, 6;
    is @l.elems, 5, 'a list of indices grows the array';
    @l[5..6] = 1, 2;
    is @l.elems, 7, 'so does a Range';
    my $i = 0..1;
    @l[$i.list] = 9, 9;
    is-deeply @l[^2], (9, 9), 'and the list of one';
}

# A sequence that is not read yet produces what the subscript asks for.
{
    my $n = 0;
    is-deeply ({ $n++ } ... 4)[lazy ^3], (0, 1, 2), 'a sequence, by its first elements';
    is $n, 3, 'which makes no more of them';
    is-deeply ({ 2 } ... 2)[lazy ^100], (2,), 'a sequence that ends';
    is-deeply (gather { take 1; take 2 })[lazy ^30], (1, 2), 'a gather';
    is-deeply (1..3).map(* + 1)[lazy ^30], (2, 3, 4), 'a map';
}

# A bind reads all of a lazy list that is the subscript.
{
    my @a = 1, 2;
    is-deeply (@a[lazy 1, 3] := (7, 8)), (7, 8), 'a bind answers the values';
    is-deeply @a.elems, 4, 'and grows the array';
    @a = 1, 2;
    @a[0, (lazy 1, 3)] := (7, (8, 9));
    is-deeply @a.elems, 2, 'not through one among other indices';
}
