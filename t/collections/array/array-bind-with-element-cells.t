use Test;

# `my @n := @!attr` binds the attribute's own Array. A `for @n { .meth }`
# loop or an element bind leaves element cells in that Array; the bind must
# not mistake it for a bound slice (a `List` of another container's cells)
# and copy it, or a later `@n.push` misses the attribute (#20674, from
# Alma's `Alma::OpScope.install`).

plan 9;

class S {
    has @.l;
    method go($v) {
        my @n := @!l;
        for @n { .WHAT }
        @n.push($v);
        "{@n} / {@!l}";
    }
}

{
    my $s = S.new;
    my @got = (1..4).map({ $s.go($_) });
    is-deeply @got, ['1 / 1', '1 2 / 1 2', '1 2 3 / 1 2 3', '1 2 3 4 / 1 2 3 4'],
        'a bound attribute array survives a for loop over it on every call';
}

class V {
    has @.l = 1, 2;
    method go { my @n := @!l; for @n { .WHAT }; @n =:= @!l }
}

{
    my $v = V.new;
    is-deeply (^3).map({ $v.go }).List, (True, True, True),
        'the binding is the attribute container from the second call on';
}

class T {
    has @.a;
    has @.b;
    method add($which, $v) {
        my @ns := $which eq 'a' ?? @!a !! @!b;
        for @ns { .WHAT }
        @ns.push($v);
    }
}

{
    my $t = T.new;
    $t.add('a', $_) for 1..3;
    $t.add('b', 9);
    is-deeply $t.a, [1, 2, 3], 'a ternary-selected attribute array keeps its binding';
    is-deeply $t.b, [9], 'the other branch is untouched';
}

{
    my @a = 1, 2;
    my $z = 5;
    @a[0] := $z;
    my @b := @a;
    ok @b =:= @a, 'binding an array that holds an element bind binds that array';
    @b.push(3);
    is-deeply @a, [5, 2, 3], 'a push through the binding reaches the source';
}

{
    my %h = a => 1, b => 2, c => 3;
    my @s := %h<a b>;
    @s = 10, 20, 30;
    is-deeply %h, %(a => 10, b => 20, c => 3), 'a bound hash slice still writes through';
}

{
    my @a = 1 .. 5;
    my @s := @a[1, 2];
    @s = 8, 9, 10;
    is-deeply @a, [1, 8, 9, 4, 5], 'a bound array slice still writes through';
}

{
    my @a = 1, 2, 3;
    for @a { .WHAT }
    my @b := @a;
    @b = 7, 8, 9, 10;
    is-deeply @a, [7, 8, 9, 10], 'a whole-array assignment through the binding is not slice-bounded';
}
