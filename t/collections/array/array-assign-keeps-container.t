use Test;

# `@a = ...` STOREs into the Array `@a` is bound to; it does not bind a new
# one (#19758). Every expected value was checked against rakudo.

plan 17;

{
    my @a = 1;
    my $w = @a.WHICH;
    @a = 2, 3;
    is @a.WHICH, $w, 'assignment keeps the .WHICH of an @ variable';
}

{
    sub f() { my @r = 1, 2; my $w = @r.WHICH; @r = 5, 6; @r.WHICH eq $w }
    ok f(), 'the same for a routine-local @ variable';
}

{
    sub g(@w) { @w = 9 }
    my @q = 1;
    my $w = @q.WHICH;
    g(@q);
    is-deeply @q, [9], 'assignment through an @ parameter reaches the caller';
    is @q.WHICH, $w, '... into the same Array';
}

{
    my Int @t = 1;
    my $w = @t.WHICH;
    @t = 4, 5;
    is @t.WHICH, $w, 'a typed array keeps its identity';
    is @t.of.^name, 'Int', '... and its element type';
    throws-like { @t = 'x' }, X::TypeCheck::Assignment, '... which is still checked';
}

{
    my @d is default(42) = 1;
    my $w = @d.WHICH;
    @d = 7;
    is @d.WHICH, $w, 'an `is default` array keeps its identity';
    is @d[5], 42, '... and its default';
}

{
    my @s[3] = 1, 2, 3;
    my $w = @s.WHICH;
    @s = 4, 5, 6;
    is @s.WHICH, $w, 'a shaped array keeps its identity';
}

{
    my int @n = 1, 2;
    my $w = @n.WHICH;
    @n = 3, 4, 5;
    is @n.WHICH, $w, 'a native array keeps its identity';
}

{
    my @a = 1, 2, 3;
    @a = 0, |@a;
    is-deeply @a, [0, 1, 2, 3], 'an RHS that reads the target sees its old contents';
}

{
    my @b = 1, 2;
    my @c = @b;
    @c.push: 3;
    is-deeply @b, [1, 2], '`@c = @b` copies';
}

{
    my @a = 1;
    my $r := @a;
    @a = 2, 3;
    is-deeply $r, [2, 3], 'a `:=` alias sees the new contents';
}

{
    my @a = 1;
    my $snap = @a;
    @a = 9;
    is-deeply $snap, $[9], 'so does an itemized holder of the Array';
}

{
    my @a = 1;
    my $w = @a.WHICH;
    for ^3 -> $i { @a = $i, $i + 1 }
    my &c = { @a = 3 };
    c();
    is @a.WHICH, $w, 'assignment in a loop and from a closure keeps the identity';
}

{
    my @a = 1;
    my $w = @a.WHICH;
    @a = (1, 2).Seq;
    is @a.WHICH, $w, 'assigning a Seq keeps the identity';
}
