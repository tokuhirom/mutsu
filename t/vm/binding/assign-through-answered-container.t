use Test;

plan 38;

# `f() = v`: the call answers a container, and the value is stored into it.
sub at(@p, $k) is rw { @p[$k] }
sub raw(\x) is rw { x }
sub inc($p is rw) { $p++ }

{
    my @a = 1, 2;
    at(@a, 0) = at(@a, 0);
    is-deeply @a, [1, 2], 'an element assigned to itself through a routine';
    at(@a, 0) = at(@a, 1);
    is-deeply @a, [2, 2], 'one element assigned to another';
    at(@a, 1) = 5;
    is-deeply @a, [2, 5], 'and the two stay apart';
    (at(@a, 0), at(@a, 1)) = at(@a, 1), at(@a, 0);
    is-deeply @a, [5, 2], 'a swap';
    my $s = 1;
    raw($s) = raw($s);
    is $s, 1, 'a variable assigned to itself through a routine';
    my &f = -> $k is raw { @a[$k] };
    f(0) = f(0);
    is-deeply @a, [5, 2], 'the same through a block';
}

{
    my $s = 1;
    my @a = 1, [2, 3];
    raw($s) = raw(@a[1]);
    is-deeply $s, [2, 3], 'the Array an element holds';
    @a[1] = 1;
    is-deeply $s, [2, 3], 'a later store into the element leaves the variable alone';
    raw($s) = 9;
    is-deeply @a, [1, 1], 'and the other way round';
    my @v = 4, 5;
    @a[0] = @v;
    raw($s) = raw(@a[0]);
    @v.push(6);
    is-deeply $s, [4, 5, 6], 'an Array is shared, not copied';
}

# `f() = |@b` stores one Slip.
{
    my @b = 4, 5;
    my $s = 1;
    raw($s) = |@b;
    is $s.raku, '$(slip(4, 5))', 'a scalar holds the Slip';
    my @a;
    raw(@a) = |@b;
    is-deeply @a, [4, 5], 'an array lists it';
    my @c;
    (raw(@c[0]), raw(@c[1])) = |@b;
    is-deeply @c, [4, 5], 'a list of calls on the left';
}

# A closure called where it is written shares the variables it hands to a call.
{
    my $r = 0;
    (-> { inc($r) })();
    is $r, 1, 'a pointy block that hands an outer variable to a routine';
    (sub ($x) { inc($r) })(5);
    is $r, 2, 'an anonymous routine';
    (sub ($x) { (-> $f is rw { $f = 9 })($r) })(5);
    is $r, 9, 'an anonymous routine that calls a block';
    (-> { my &g = -> $f is rw { $f = 10 }; g($r); is $r, 10, 'seen inside' })();
    is $r, 10, 'a block in a variable';
    (sub { (-> \f { f = 11 })($r) })();
    is $r, 11, 'a sigilless parameter';
    my @l = 1, 2;
    (sub ($e) { inc(@l[0]) })(5);
    is-deeply @l, [2, 2], 'an element';
    my class A { method m { my $q = 0; (-> { inc($q) })(); $q } }
    is A.m, 1, 'in a method';
}

# One value is its own element 0, as a container too.
{
    my @a = 1, [2, 3];
    is @a[0;0], 1, '@a[0;0] of a plain value';
    inc(@a[0;0]);
    is-deeply @a, [2, [2, 3]], 'as an is rw argument';
    my $z := @a[0;0];
    $z = 5;
    is-deeply @a, [5, [2, 3]], 'bound to a name';
    $_++ for @a[0;0];
    is-deeply @a, [6, [2, 3]], 'as the source of a for';
    given @a[0;0] { $_ = 7 }
    is-deeply @a, [7, [2, 3]], 'as a topic';
    @a[0;0] andthen { $_ = 8 };
    is-deeply @a, [8, [2, 3]], 'andthen';
    @a[0;0;0]++;
    is-deeply @a, [9, [2, 3]], 'three dimensions';
    inc(@a[1;0]);
    is-deeply @a, [9, [3, 3]], 'an element of a row';
    dies-ok { inc(@a[0;1]) }, 'position 1 of a plain value';
    is-deeply @a, [9, [3, 3]], 'and nothing changes';
    my @m = 1, 2;
    $_++ for @m[*;0];
    is-deeply @m, [2, 3], 'a slice of plain values';
}

# %h.push stacks the elements of a Slip.
{
    my @b = 4, 5;
    my %h = a => 1;
    %h.push: (a => @b.Slip);
    is-deeply %h, {a => [1, 4, 5]}, 'push onto one value';
    %h.push: (a => slip(6, 7));
    is-deeply %h, {a => [1, 4, 5, 6, 7]}, 'push onto a stack';
    %h.append: (a => slip(8, 9));
    is-deeply %h, {a => [1, 4, 5, 6, 7, 8, 9]}, 'append';
    %h.push: (a => [1, 2]);
    is %h<a>.elems, 8, 'an Array is one element for push';
    my %g = a => 1;
    %g.push: (a => (2, 3));
    is-deeply %g, {a => [1, (2, 3)]}, 'and so is a List';
    %g.append: (a => (4, 5));
    is-deeply %g, {a => [1, (2, 3), 4, 5]}, 'append lists it';
}
