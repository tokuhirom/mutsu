use Test;

# `**@r` beside named parameters: every positional argument is one element,
# whichever way the call is made and however often.

plan 26;

sub f(\h, $n, **@r, :$x, :&c) { @r }
sub g(**@r, :$x) { @r }
sub h(**@r, *%o) { @r, %o }
multi m(\h, $n, **@r, :$x) { @r }
multi m(Str $s) { $s }

for ^3 {
    is-deeply f(1, 2, 3, 4), [3, 4], "scalars ($_)";
}
for ^2 {
    is-deeply f(1, 2), [], "no argument left ($_)";
    is-deeply f(1, 2, (3, 4), [5, 6], :x), [(3, 4), [5, 6]], "lists stay whole ($_)";
}
my @a = 7, 8;
my %h = a => 1;
my $s = 9;
is-deeply f(1, 2, @a, %h, $s), [[7, 8], {a => 1}, 9], 'variables';
is-deeply m(1, 2, @a, 5, :x), [[7, 8], 5], 'a multi candidate';
is-deeply m(1, 2, @a, 5, :x), [[7, 8], 5], '... again';
is-deeply g((1, 2).Slip, 3, :x), [1, 2, 3], 'a Slip slips in';
is-deeply g(|(1, 2), 3, :x), [1, 2, 3], 'so does a flattened list';
is-deeply g(1..3, :x), [1..3,], 'a lone Range is one element';
is g((1, 2, 3).Seq, :x).elems, 1, 'a lone Seq is one element';
is-deeply g(Nil, Int, :x), [Any, Int], 'Nil and a type object';
is-deeply g(:x), [], 'only a named argument';
is-deeply h(1, (2, 3), a => 4, :b), ([1, (2, 3)], {a => 4, :b}), 'with a slurpy hash';
is-deeply g((a => 1), 'b' => 2, :x).elems, 2, 'positional Pairs are elements';

# The list is the callee's own, its elements are not.
sub grow(**@r, :$x) { @r.push(0); @r[0] = 'new'; @r.elems }
is grow($s, @a, :x), 3, 'the list can grow';
is $s, 9, '... and a store into it stays there';
sub into(**@r, :$x) { @r[0].push(1); @r[0][0] = 'z' }
into(@a, :x);
is-deeply @a, ['z', 8, 1], 'an array inside is the caller\'s';
is g(@a, :x)[0].VAR.^name, 'Scalar', 'an array is held in a container';

sub outer(\h, $n, **@also, :$x) { inner(h, $n, |@also, :$x) }
sub inner(\h, $n, **@also, :$x) { @also.elems ~ ($x // '-') }
is outer(1, 2, (3, 4), 5, :x(6)), '26', 'handed on';
is outer(1, 2), '0-', '... when empty';
is (for ^3 { g($_, [$_], :x) }).elems, 3, 'in a loop';
{
    my @kept;
    @kept.push(g($_, :x)) for ^3;
    is-deeply @kept, [[0], [1], [2]], 'each call has a list of its own';
}
