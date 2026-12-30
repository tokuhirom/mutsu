use Test;

# `.map` on an array read through its element containers, `.eager` / `.List` of
# an unread `.map`, and `.List` of an array, each on its short path (#24358).

plan 34;

my @a = 1, 2, 3;

# The elements handed out by `{ $_ }` are the array's containers.
for ^2 {
    my $r = @a.map({ $_ }).eager;
    isa-ok $r, List, '.eager is a List';
    is-deeply $r.List, (1, 2, 3), '... of the elements';
}
{
    my @b = 1, 2, 3;
    my $r = @b.map({ $_ }).eager;
    $r[0] = 5;
    is-deeply @b, [5, 2, 3], '.eager hands out the containers';
    my $l = @b.map({ $_ }).List;
    $l[1] = 6;
    is-deeply @b, [5, 6, 3], '.List hands out the containers';
}

# A callback with an effect sees the array as it goes.
{
    my @b = 1, 2, 3;
    my $r = @b.map({ @b.push(9) if @b.elems < 5; $_ }).eager;
    is-deeply $r.List, (1, 2, 3, 9, 9), 'elements the callback pushes are reached';
}
{
    my @b = 1, 2, 3;
    my @log;
    my $r = @b.map({ @log.push("a$_"); $_ }).map({ @log.push("b$_"); $_ }).eager;
    is @log.join(' '), 'a1 b1 a2 b2 a3 b3', 'two callbacks interleave';
    is $r.join(' '), '1 2 3', '... and give the elements';
}
{
    my @b = 1, 2, 3;
    my $r = @b.map({ $_ = $_ * 2; $_ }).eager;
    is-deeply @b, [2, 4, 6], 'a callback writes its topic into the array';
    is $r.join(' '), '2 4 6', '... and answers the written elements';
}

# Consumption, errors, `last`.
{
    my $s = @a.map({ $_ });
    $s.eager;
    dies-ok { $s.eager }, 'a Seq is eager once';
    my $m = @a.map({ $_ });
    $m.List;
    dies-ok { $m.List }, '... and listed once';
}
throws-like { @a.map({ die "no" if $_ == 2; $_ }).eager }, X::AdHoc, 'a dying callback dies in .eager';
is-deeply @a.map({ last if $_ == 3; $_ }).eager.List, (1, 2), '`last` ends the map';
is-deeply @a.map({ next if $_ == 2; $_ }).eager.List, (1, 3), '`next` skips an element';
is-deeply [].map({ $_ }).eager.List, (), 'an empty array';
is-deeply @a.map({ |($_, $_) }).eager.List, (1, 1, 2, 2, 3, 3), 'a Slip is flattened';
is-deeply @a.map(-> $x, $y? { $x }).eager.List, (1, 3), 'two parameters take two elements';
is-deeply @a.values.map({ $_ }).eager.List, (1, 2, 3), '.values.map';
is-deeply @a.kv.map(-> $k, $v { $k * $v }).eager.List, (0, 2, 6), '.kv.map';
is-deeply @a.grep(* > 1).eager.List, (2, 3), '.grep.eager';

# `.List` of an array.
{
    my @b = [1, 2], 3;
    my $l = @b.List;
    isa-ok $l, List, '@b.List is a List';
    is-deeply $l, ([1, 2], 3), '... of the values';
    throws-like { $l[1] = 9 }, X::Assignment::RO, '... which cannot be assigned';
    @b[1] = 4;
    is $l[1], 3, '... and do not follow the array';
    $l[0][0] = 7;
    is-deeply @b, [[7, 2], 4], 'an inner array is shared';
}
{
    my @h;
    @h[2] = 1;
    is-deeply @h.List, (Nil, Nil, 1), 'a hole is Nil';
    my @s[2;2] = (1, 2), (3, 4);
    is-deeply @s.List, (1, 2, 3, 4), 'a shaped array lists its leaves';
    my int @n = 1, 2;
    is-deeply @n.List, (1, 2), 'a native array';
    is-deeply (1 ... *)[^3].List, (1, 2, 3), 'a slice of a sequence';
    my @z = lazy 1 ... 3;
    throws-like { @z.List }, X::Cannot::Lazy, 'a lazy array refuses';
}
{
    my class Own is Array { method List { 'own' } }
    is Own.new(1, 2).List, 'own', 'a method List of a subclass';
    is ([1, 2] but role { method List { 'mixed' } }).List, 'mixed', '... and of a mixed in role';
}
