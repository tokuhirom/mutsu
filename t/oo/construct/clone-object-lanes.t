# `Mu.clone` of a user class: called directly, in `>>.clone` and in `.map`.
use Test;

plan 24;

class P { has $.x is rw; has @.l; has %.h; has $!secret = 7; method secret { $!secret } }
class Defaulted { has @.l = (); has %.h = (); method put($v) { @!l.push($v); %!h{$v} = 1 } }
class Mine { has $.n; method clone { Mine.new(n => $!n + 100) } }
class Child is P { has $.y }
class Text is Str { has $.tag }
class Walks does Iterable { has @.w; method iterator { @!w.iterator } }

{
    my @p = P.new(x => 1, l => [1, 2]), P.new(x => 2, h => { a => 1 });
    my @q = @p>>.clone;
    is @q.elems, 2, '>>.clone gives an object each';
    is @q.map(*.x).join(','), '1,2', 'with the same attributes';
    nok @q[0] === @p[0], 'and an identity of its own';
    @q[0].x = 9;
    is @p[0].x, 1, 'a scalar attribute is the clone\'s own';
    @q[0].l.push(3);
    is @p[0].l.elems, 3, 'a filled array is shared';
    @q[1].h<b> = 2;
    is @p[1].h.elems, 2, 'and so is a filled hash';
    is @q[1].secret, 7, 'a private attribute is copied';
}

{
    my @p = P.new(x => 1), P.new(x => 2);
    my @q = @p>>.clone;
    @q[0].l.push(1);
    is @p[0].l.elems, 0, 'an array nobody filled is each object\'s own';
    @q[1].h<a> = 1;
    is @p[1].h.elems, 0, 'and so is a hash';
    my $d = Defaulted.new;
    my $e = ($d,)>>.clone[0];
    $e.put(5);
    is $d.l.elems, 1, 'an empty array a default made is shared';
    is $d.h.elems, 1, 'and so is a hash';
}

{
    my @m = Mine.new(n => 1), Mine.new(n => 2);
    is @m>>.clone.map(*.n).join(','), '101,102', 'a clone method of the class is called';
    is @m.map(*.clone).map(*.n).join(','), '101,102', 'in .map too';
    my $c = Child.new(x => 1, y => 2).clone;
    is "$c.x() $c.y()", '1 2', 'inherited attributes are copied';
    is Child.new(x => 1, y => 2).clone(x => 5).x, 5, 'a twiddle sets one of them';
    isa-ok (Child.new,)>>.clone[0], Child, 'the class is kept';
}

{
    my $t = Text.new(value => 'abc', tag => 'T');
    my $c = $t.clone;
    isa-ok $c, Text, 'a subclass of Str stays one';
    is ~$c, 'abc', 'with its text';
    is $c.tag, 'T', 'and its attribute';
    is ($t,)>>.clone[0].tag, 'T', 'in >>.clone too';
}

{
    my @o = (1, P.new(x => 3), 'a');
    my @c = @o>>.clone;
    is @c[1].x, 3, 'an object among other values';
    is "@c[0] @c[2]", '1 a', 'which stay what they are';
    my $n = 0;
    my @all;
    for ^300 { @all.push: @o[1].clone; $n += @all[*-1].x }
    is $n, 900, 'the same call many times';
    is @all.unique.elems, 300, 'gives a new object each time';
}
