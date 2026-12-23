use Test;

plan 52;

# `for @a[0] { }` binds the element's own container: nothing is created unless
# the body writes, and every other alias of the element sees the write (#23183).

{
    my @a = 1, 2;
    for @a[5] { }
    is-deeply @a, [1, 2], 'a loop over a missing element leaves the array alone';
    for @a[3] { $_ = 9 }
    is @a.elems, 4, 'and a write creates it';
    is @a[3], 9, 'with the value';
    for @a[4] { $_++ }
    is @a[4], 1, 'a step creates it, too';
    for @a[6] <-> $x { $x++ }
    is @a[6], 1, 'also through a parameter';
}
{
    my %h;
    for %h<x> { }
    is %h.elems, 0, 'a missing key stays missing';
    for %h<x><y> { }
    is %h.elems, 0, 'also a nested one';
    for %h<x><y> -> $v is copy { $v = 1 }
    is %h.elems, 0, 'and one a copying parameter reads';
    for %h<x><y> { $_ = 3 }
    is-deeply %h, %(x => %(y => 3)), 'a write creates the path';
    for %h<p q> { $_ = 1 }
    is %h<p q>.join(' '), '1 1', 'a write creates each key of a slice';
}
{
    my %h = a => 1;
    for %h{'a'} { %h<a> = 5; $_++ }
    is %h<a>, 6, 'the topic sees a store to the element in the body';
    for %h<a> { %h<a>:delete; $_ = 8 }
    is %h.elems, 0, 'a deleted element is not stored back';
}
{
    my @a = 1, 2;
    for @a[0] { @a = () }
    is @a.elems, 0, 'nor one of an array the body emptied';
    @a = 1, 2;
    for @a[0] { @a = 5, 6, 7; $_ = 1 }
    is-deeply @a, [5, 6, 7], 'an array assigned in the body has new elements';
    @a = 1, 2;
    try { for @a[0] { $_ = 5; die 'x' } }
    is @a[0], 5, 'a write before an exception stays';
}
{
    my @a = 1, 2;
    my @c;
    for @a[0] { @c.push({ $_ }) }
    @a[0] = 9;
    is @c[0](), 9, 'a closure holds the element';
    my $k;
    for @a[0] { $k := $_ }
    $k = 6;
    is @a[0], 6, 'and so does a binding';
    my @names;
    for @a[0] { @names.push: .VAR.name }
    is @names[0], '@a', 'the container is named after the array';
    my $u = 1;
    for $u { @names.push: .VAR.name }
    is @names[1], '$u', 'and that of a scalar after the scalar';
}
{
    my @a = 1, 2, 3;
    my @i = 0, 2;
    for @a[@i] { $_++ }
    is-deeply @a, [2, 2, 4], 'a list held by a variable selects containers';
    my $r := 0 .. 1;
    for @a[$r] { $_ = 0 }
    is-deeply @a, [0, 0, 4], 'and so does a range';
    my %h = a => 1, b => 2;
    my @k = <a c>;
    for %h{@k} { $_ = 7 }
    is-deeply %h, %(a => 7, b => 2, c => 7), 'and a list of keys';
    my $n = 0;
    for @a[$n++] { $_ = 5 }
    is $n, 1, 'the index is evaluated once';
}
{
    class Holder { has @.list = 1, 2; has %.map = a => 1; method AT-POS($i) is rw { @!list[$i] } }
    my $o = Holder.new;
    for $o.list[0] { $_ = 9 }
    is $o.list[0], 9, 'an element reached through an accessor';
    for $o.map<a> { $_ = 9 }
    is $o.map<a>, 9, 'and a key';
    for $o[1] { $_ = 8 }
    is $o.list[1], 8, 'and an element the object answers';
}
{
    my int @n = 1, 2;
    for @n[0] { $_ = 9 }
    is @n[0], 9, 'an element of a native array';
    my @s[2] = 1, 2;
    for @s[0] { $_ = 9 }
    is @s[0], 9, 'and of a shaped one';
    my Int @t = 1, 2;
    throws-like { for @t[0] { $_ = 'x' } }, X::TypeCheck::Assignment,
        'a typed element checks what is stored';
    is @t[0], 1, 'and keeps its value';
}
{
    my $l = (1, 2);
    throws-like { for $l[0] { $_ = 3 } }, X::AdHoc, message => /immutable/, 'an element of a List is a value';
    my $m = Map.new((a => 1));
    dies-ok { for $m<a> { $_ = 2 } }, 'and so is one of a Map';
    is $l[0] + $m<a>, 2, 'which stays as it was';
}
{
    my @a = [1, 2], [3, 4];
    my $n = 0;
    for @a[0] { .push(9); $n++ }
    is $n, 1, 'an Array held by an element is one item';
    is-deeply @a[0], [1, 2, 9], 'and is changed in place';
    for @a[1][0] -> $x is rw { $x = 7 }
    is @a[1][0], 7, 'a nested element';
    @a[0] := (3, 4);
    $n = 0;
    for @a[0] { $n++ }
    is $n, 2, 'a List bound in place of the element is iterated';
    my $l = (1, (2, 3));
    $n = 0;
    for $l[1] { $n++ }
    is $n, 2, 'and so is a List in a List';
    'ab' ~~ /(.)+/;
    is (.Str for $/[0]).join('-'), 'a-b', 'and a quantified capture';
}
{
    my @a = 1, 2;
    for @a[0] -> $x is copy { $x = 7 }
    is @a[0], 1, 'a copy is a copy';
    dies-ok { for @a[0] -> $x { $x = 7 } }, 'a plain parameter is read-only';
    for @a[0] -> \x { x = 7 }
    is @a[0], 7, 'a sigilless one is the container';
    .++ for @a[*-1];
    is @a[1], 3, 'the modifier form, from the end';
}
{
    my @a = [1, 2], [3, 4];
    for @a[1] -> @row { @row.push(5) }
    is-deeply @a[1], [3, 4, 5], 'an array parameter binds the Array itself';
    for @a[0] -> [$p, $q] { is "$p$q", '12', 'a sub-signature unpacks it' }
}

{
    # A list held in a scalar is one position: its element count.
    my @a = 1, 2, 3;
    my $i = (0, 1);
    my $n = 0;
    for @a[$i] { $n++; $_ = 9 }
    is $n, 1, 'an itemized index names one element';
    is-deeply @a, [1, 2, 9], 'the one its count selects';
    my $x := @a[$i];
    $x = 7;
    is-deeply @a, [1, 2, 7], 'and so it does for a bind';
    @a[$i]++;
    is-deeply @a, [1, 2, 8], 'for a step';
    sub f($x is rw) { $x = 0 }
    f(@a[$i]);
    is-deeply @a, [1, 2, 0], 'and for a container argument';
    my @s[2;2] = (1, 2), (3, 4);
    my @r;
    @r.push($_) for @s[1];
    is-deeply @r, [3, 4], 'a row of a shaped array is no element container';
}

{
    my @a;
    @a[0] = (1, 2).Slip;
    my $n = 0;
    $n++ for @a[0];
    is $n, 2, 'a Slip held by the element is spliced in';
}
