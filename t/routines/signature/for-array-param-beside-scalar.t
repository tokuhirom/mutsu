use Test;

# `for ... -> $i, @a`: an array parameter beside another one, in a body that
# only reads it (bound straight into its slot) and in ones that write to it.

plan 17;

sub push9(@x) { @x.push(9) }
my @p = [1, 2], [3, 4, 5];

{
    my @out;
    for @p.kv -> $i, @a { @out.push: "$i:" ~ @a.elems ~ ':' ~ (@a[0] + @a[1]) ~ ':' ~ @a.join(',') }
    is @out, ['0:2:3:1,2', '1:3:7:3,4,5'], 'reads of the parameter';
}
{
    class C {
        has @.w = 1, 2;
        method m(@a)  { @a.elems }
        method add(@a) { @a.push(0) }
        method t(@p)  { my @r; for @p.kv -> $i, @a { @r.push(self.m(@a) * @!w[$i]) }; @r }
        method u(@p)  { for @p.kv -> $i, @a { self.add(@a) } }
    }
    is C.new.t(@p), [2, 6], 'the parameter as a method argument';
    my @q = [1], [2];
    C.new.u(@q);
    is-deeply @q, [[1, 0], [2, 0]], '... which the method may change';
}
{
    my @a = 1, 2, 3;
    my $s = 0;
    for @p.kv -> $i, @a { $s += @a[0] * ($i + 1) }
    is $s, 7, 'a parameter shadowing an array';
    is @a, [1, 2, 3], '... which keeps its elements';
}
{
    my @s;
    for (1, 2), (3, 4) -> @a, @b { @s.push(@a.sum * @b[1]) }
    is @s, [12], 'two array parameters';
}
{
    my @s;
    for (1, 2), 'x', 1 .. 3, 'y' -> @a, $b { @s.push($b ~ @a.elems) }
    is @s, ['x2', 'y3'], 'a List and a Range element';
}
{
    my @q = [1, 2], [3, 4];
    for @q.kv -> $i, @a { @a.push(7) }
    is-deeply @q, [[1, 2, 7], [3, 4, 7]], '`.push` on the parameter reaches the element';
    for @q.kv -> $i, @a { @a[0] = $i }
    is-deeply @q, [[0, 2, 7], [1, 4, 7]], '... and an element store';
    for @q.kv -> $i, @a { @a[1]++ }
    is-deeply @q, [[0, 3, 7], [1, 5, 7]], '... and an increment';
    for @q.kv -> $i, @a { push9(@a) if $i }
    is-deeply @q, [[0, 3, 7], [1, 5, 7, 9]], '... and a sub that pushes';
    for @q.kv -> $i, @a { $_++ for @a }
    is-deeply @q, [[1, 4, 8], [2, 6, 8, 10]], '... and a loop over it';
}
{
    my @f;
    for @p.kv -> $i, @a { @f.push({ @a.elems + $i }) }
    is @f.map({ $_() }), (2, 4), 'closures capture the parameter';
}
{
    my @l;
    for @p.kv -> $i, @a { @l.push(@a) }
    is-deeply @l, [[1, 2], [3, 4, 5]], 'the parameter pushed whole';
}
{
    my @l;
    for @p.kv -> $i, @a { @l.push(EVAL '@a.elems') }
    is @l, [2, 3], 'EVAL sees the parameter';
}
throws-like { for [1, 2], [3], [4] -> @a, @b { @a.elems } }, Exception,
    message => /'Too few positionals passed; expected 2 arguments but got 1'/,
    'a short last batch';
{
    my @s;
    for ^400 { my @one = $_; @one.push(1); my @w = 'a b'; @s = @one.elems, @w.elems, @one[0] }
    is @s, [2, 1, 399], '`my @x = <one value>` makes a one-element Array';
}
