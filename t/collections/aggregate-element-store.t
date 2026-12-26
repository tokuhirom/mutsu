# An Array, List or Hash stored into an element of a container (`%h{$k} =
# @x.clone`): the element holds it by reference, as one item. Every store runs
# often enough to pass through the short paths and compiled bodies.
use Test;

plan 32;

my class Store {
    has %!h;
    has @!a;
    has $.n = 0;
    method copy($k, @x) { $!n++; %!h{$k} = @x.clone; $!n }
    method keep($k, $v) { %!h{$k} = $v }
    method slot($i, $v) { @!a[$i] = $v }
    method h($k) { %!h{$k} }
    method a($i) { @!a[$i] }
    method hash { %!h }
    method me { %!h<me> = %!h.self; %!h<me><me><me>.elems }
}

my $s = Store.new;
my @src = 1, 2;
$s.copy("k$_", @src) for ^500;
is $s.n, 500, 'every call counted once';
is-deeply $s.h('k7'), $[1, 2], 'the element holds the copy as one item';
@src.push(3);
is-deeply $s.h('k7'), $[1, 2], 'the copy does not follow its source';
nok $s.h('k7') === $s.h('k8'), 'each element has its own copy';
$s.h('k7').push(9);
is-deeply $s.h('k7'), $[1, 2, 9], 'the element is the container';
is-deeply $s.h('k8'), $[1, 2], 'its neighbour is another';

{
    my $n = 0;
    $n++ for $s.keep('x', [1, 2, 3]);
    is $n, 1, 'the store answers one item';
}
{
    my ($list, $array, $hash);
    for ^400 {
        $s.keep('list', (1, 2, 3));
        $s.keep('array', [4, 5]);
        $s.keep('hash', { a => 1 });
        $list = $s.h('list'); $array = $s.h('array'); $hash = $s.h('hash');
    }
    is-deeply $list, $(1, 2, 3), 'a List stays a List';
    dies-ok { $list[0] = 1 }, 'and immutable';
    is-deeply $array, $[4, 5], 'an Array';
    is-deeply $hash, ${ a => 1 }, 'a Hash';
}
{
    my $shared = [1];
    $s.keep('shared', $shared) for ^400;
    $shared.push(2);
    is-deeply $s.h('shared'), $[1, 2], 'an Array in a scalar is shared, not copied';
    $s.keep('shared', 5) for ^3;
    is-deeply $shared, $[1, 2], 'and replacing the element leaves it';
    is $s.h('shared'), 5, 'the new value is there';
}
{
    $s.slot(0, 0);
    $s.slot(0, [$_, $_]) for ^400;
    is-deeply $s.a(0), $[399, 399], 'an array element';
    $s.slot(1, { b => 2 }) for ^400;
    is-deeply $s.a(1), ${ b => 2 }, 'an appended one';
    $s.slot(4, (7,)) for ^3;
    nok $s.a(3).defined, 'a gap stays undefined';
    is-deeply $s.a(4), $(7,), 'past the gap';
}
is Store.new.me, 1, 'a hash that holds itself';

{
    my @a; my %h;
    for ^400 {
        @a[$_ % 4] = (1, 2).Array;
        %h{$_ % 4} = %( :$_ );
    }
    is-deeply @a, [[1, 2], [1, 2], [1, 2], [1, 2]], 'lexical array';
    is-deeply %h<3>, ${ _ => 399 }, 'lexical hash';
    @a[0] = @a.self;
    ok @a[0][0][0] =:= @a[0][0][0] && @a[0].elems == 4, 'an array that holds itself';
    my $c = 0;
    my \bound = (@a[1] := my $v);
    @a[1] = [8] for ^3;
    is-deeply $v, $[8], 'a bound element is written through';
}
{
    my Array %t;
    my Int @i;
    for ^300 { %t<a> = [$_] }
    is-deeply %t<a>, $[299], 'typed as Array';
    dies-ok { %t<a> = 5 }, 'which refuses an Int';
    dies-ok { @i[0] = [1] }, 'an Int array refuses an Array';
    my Int %ih;
    dies-ok { %ih<a> = [1] }, 'an Int hash too';
}
{
    my @jag[2;2];
    dies-ok { @jag[0] = [1, 2, 3] }, 'a shaped array keeps its shape';
}
{
    role Loud { method loud { 'loud' } }
    my @r = (1, 2); @r does Loud;
    my %h;
    %h<r> = @r.clone for ^300;
    is %h<r>.elems, 2, 'an Array with a role';
    my $o = [1] but Loud;
    %h<o> = $o for ^300;
    is %h<o>.loud, 'loud', 'and one mixed into';
}
{
    my class Fail { has %!h; has $.n = 0; method m($k, $v) { $!n = $!n + 1; %!h{$k} = $v; $!n } }
    my $f = Fail.new;
    $f.m('a', $_) for ^400;
    $f.m('s', slip(1, 2)) for ^20;
    $f.m(7, $_) for ^20;
    is $f.n, 440, 'a store left to the frame does not repeat what came before';
    is $f.m(1.5, [3]), 441, 'nor with another key';
}
