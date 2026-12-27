use Test;

# `$(EXPR)` is a Scalar around its value: what a sigilless name, a `$x :=` or a
# loop's raw parameter binds.

plan 27;

{
    my \x = $(5);
    is x.VAR.^name, 'Scalar', 'an item of a value is a Scalar';
    x = 6;
    is x, 6, 'that can be assigned';
    my \y = 5.item;
    y++;
    is y, 6, '.item too';
}

for $(1, 2), 'List', ${a => 1}, 'Hash', $[1, 2], 'Array' -> \item, $of {
    my \x = $(item);
    is x.VAR.^name, 'Scalar', "an itemized $of is in a Scalar";
    dies-ok { x = 9 }, '... which is read-only';
}

{
    my %h = a => 1;
    sub f(\x) { x.VAR.^name }
    is f($%h), 'Scalar', 'an itemized Hash as an argument';
    is f(%h), 'Hash', 'a plain Hash is itself';
    given $%h { is .VAR.^name, 'Scalar', 'and as a topic' }
}

{
    my $s = 5;
    my \x = $($s);
    x = 6;
    is $s, 6, 'an item of a variable is the variable';
    my @a = 1, 2;
    my \e = $(@a[0]);
    e = 7;
    is-deeply @a, [7, 2], 'an item of an element is the element';
    my %h;
    my \n = $(%h<new>);
    is %h.elems, 0, 'an item of a missing element creates nothing';
    n = 3;
    is-deeply %h, {new => 3}, 'until it is assigned';
    my class A { has $.v is rw = 3 }
    my $o = A.new;
    my \v = $($o.v);
    v = 8;
    is $o.v, 8, 'an item of an accessor is the attribute';
    sub rw is rw { $s }
    my \r = $(rw());
    r = 9;
    is $s, 9, 'an item of an is rw call is what it returns';
}

{
    my @a = [1, 2], 3;
    my $x := $(@a[0]);
    dies-ok { $x = 9 }, 'an item of an element that holds an Array is read-only';
    is-deeply @a, [[1, 2], 3], 'and the element keeps its Array';
    $x.push(3);
    is-deeply @a, [[1, 2, 3], 3], 'which is the same Array';
}

{
    my @seen;
    for 1 .. 2 { my \x = $($_); x += 10; @seen.push(x) }
    is-deeply @seen, [11, 12], 'an item of a topic that is a value is a new Scalar';
    my @a = 1, 2;
    for @a { my \x = $($_); x++ }
    is-deeply @a, [2, 3], 'an item of a topic that is an element is the element';
}

{
    my $s = 5;
    for $($s) -> \x { x = 6 }
    is $s, 6, 'for $($s) goes over the variable';
    for $($s) { $_ = 7 }
    is $s, 7, 'with $_ too';
    for $(5) -> \x { x = 8; is x, 8, 'for $(5) goes over a new Scalar' }
    for $(5) { $_ = 8; is $_, 8, 'with $_ too' }
}
