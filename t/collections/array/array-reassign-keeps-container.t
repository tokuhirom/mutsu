use Test;

# `@x = <list>` and `@!x = <list>` refill the container the variable or the
# attribute holds; every other name of that container sees the new contents.

plan 29;

sub hot(&f, $n = 50) { my $r; $r = f() for ^$n; $r }

{
    my @a = 1, 2;
    my $list = (0, @a);
    my @b := @a;
    @a = 3, 4, 5;
    is-deeply $list[1].List, (3, 4, 5), 'a List that holds the array sees the assignment';
    is-deeply @b, [3, 4, 5], 'so does an alias';
    my @src = 7, 8;
    @a = @src;
    @src.push(9);
    is-deeply @a, [7, 8], 'the source stays a separate array';
    is @a.VAR.name, '@a', 'the array keeps its own name';
}
{
    my @a = 1, 2, 3;
    @a = @a;
    is-deeply @a, [1, 2, 3], 'assigned to itself';
    @a = @a.reverse;
    is-deeply @a, [3, 2, 1], 'assigned from its own Seq';
    @a = |@a, 9;
    is-deeply @a, [3, 2, 1, 9], 'assigned from a list that slips it';
    @a = |@a;
    is-deeply @a, [3, 2, 1, 9], 'assigned from its own Slip';
    @a = (Nil, 1);
    is-deeply @a, [Any, 1], 'a Nil element decays to Any';
    @a = $(1, 2);
    is @a.elems, 1, 'an itemized list is one element';
    my $slip = |(4, 5);
    @a = $slip;
    is @a.elems, 1, 'so is a Slip a scalar holds';
    @a = |(1..*);
    is @a[20], 21, 'a slipped endless range stays lazy';
    @a = ();
    is-deeply @a, [], 'an empty list empties it';
}
{
    my @a = 1, 2;
    my &read = { @a.join(',') };
    my &write = { @a = 'x', 'y' };
    @a = 3, 4;
    is read(), '3,4', 'a closure sees the assignment';
    write();
    is-deeply @a, ['x', 'y'], "and the frame a closure's";
}
{
    my Int @t = 1, 2;
    dies-ok { @t = 'a', 'b' }, 'a typed array still checks its elements';
    @t = 5, 6;
    is @t.of, Int, 'and keeps its type';
    my @d is default(42) = 1, 2;
    @d = 3, 4;
    is @d[7], 42, 'a default is kept';
}
{
    my @x = 1, 2;
    @x = 1, @x;
    ok @x[1] =:= @x || @x[1].elems == 2, 'an array assigned a list that holds it';
}

sub par(@p is copy, $n) { for ^$n -> $i { @p = |@p.head(1), $i }; @p }
{
    my @orig = 5, 6;
    is-deeply par(@orig, 40), [5, 39], 'an `is copy` parameter';
    is-deeply @orig, [5, 6], "leaves the caller's array alone";
}

class C {
    has @.a = 1, 2;
    has Int @.t = 1, 2;
    method set(@v) { @!a = @v }
    method setl(*@v) { @!a = |@v; self }
    method sett(@v) { @!t = @v }
    method same { @!a = @!a; @!a }
}
{
    my $c = C.new;
    my $held = $c.a;
    my @v = 3, 4;
    hot { $c.set(@v) };
    is-deeply $held, [3, 4], 'the attribute keeps its container';
    @v.push(5);
    is-deeply $c.a, [3, 4], 'which is not the source';
    is-deeply hot({ $c.setl(7, 8).a }), [7, 8], 'a slipped list';
    is-deeply $c.same, [7, 8], 'the attribute assigned to itself';
    $c.set((Nil, 2));
    is-deeply $c.a, [Any, 2], 'a Nil element';
    hot { $c.sett([4, 5]) };
    dies-ok { $c.sett(['x']) }, 'a typed attribute still checks';
    my $d = $c.clone;
    $c.set([1, 1]);
    $d.set([2, 2]);
    is $d.a.join(','), '2,2', 'a clone after its own assignment';
    my $e = C.new(a => [9,]);
    hot { $e.set([1, 2, 3]) };
    is-deeply $e.a, [1, 2, 3], 'another object through the same method';
}
