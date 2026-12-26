use Test;

# A store or a removal through an element method reaches the container the
# receiver stands for (#24639).

plan 38;

# `Any.ASSIGN-POS`: a value that is no list is its own element 0.
{
    my @a = 5, 6;
    @a[0].ASSIGN-POS(0, 7);
    is-deeply @a, [7, 6], 'an element';
    my %h = a => 5;
    %h<a>.ASSIGN-POS(0, 7);
    is-deeply %h, %(a => 7), 'a value of a hash';
    my @e;
    @e[0].ASSIGN-POS(1, 7);
    is @e[0][1], 7, 'an element that does not exist';
}
{
    my $v = 5;
    sub f($x is rw) { $x.ASSIGN-POS(0, 7) }
    f($v);
    is $v, 7, 'an rw parameter';
    my $u;
    f($u);
    is-deeply $u, [7], 'an undefined one becomes an Array';
    sub g(\x) { x.ASSIGN-POS(0, 8) }
    g($v);
    is $v, 8, 'a sigilless parameter';
    my $w := $v;
    $w.ASSIGN-POS(0, 9);
    is $v, 9, 'an alias';
    sub r($x) { $x.ASSIGN-POS(0, 1) }
    dies-ok { r($v) }, 'a readonly parameter is refused';
    my Int $i = 5;
    throws-like { f($i); $i.ASSIGN-POS(0, 'a') }, X::TypeCheck::Assignment, 'the type is checked';
}
{
    my $u;
    sub k($x is rw) { $x.ASSIGN-KEY('a', 1) }
    k($u);
    is-deeply $u, {a => 1}, 'ASSIGN-KEY of an rw parameter';
    my %h;
    k(%h<k>);
    is-deeply %h<k>, {a => 1}, 'and of a value that does not exist';
    my $b;
    sub b($x is rw) { $x.BIND-KEY('a', 1) }
    b($b);
    is $b<a>, 1, 'BIND-KEY';
}
{
    class Attr {
        has $.x is rw;
        has $!y;
        method own     { $!x.ASSIGN-POS(0, 8) }
        method push    { $!y.push(7); $!y }
        method key     { $!y = Any; $!y.ASSIGN-KEY('a', 7); $!y }
    }
    my $o = Attr.new(x => 5);
    $o.x.ASSIGN-POS(0, 7);
    is $o.x, 7, 'an rw accessor';
    $o.own;
    is $o.x, 8, 'the attribute itself';
    is-deeply $o.push, [7], '.push on an undefined attribute';
    is-deeply $o.key, {a => 7}, 'and ASSIGN-KEY';
}
{
    my $v = 5;
    is $v.ASSIGN-POS(0, 0, 7), 7, 'several indices, all 0';
    is $v, 7, 'store the value';
    throws-like { $v.ASSIGN-POS(0, 1, 7) }, X::OutOfRange, 'another is out of range';
    class C { }
    for Date.new('2026-01-01'), C.new, set(1), {a => 1}, now, * + 1 -> $value {
        my $held = $value;
        $held.ASSIGN-POS(0, 7);
        is $held, 7, "a variable holding a {$value.^name}";
    }
    throws-like { 5.ASSIGN-POS(0, 7) }, X::Assignment::RO, 'a value in no container';
    throws-like { Date.new('2026-01-01').ASSIGN-POS(0, 7) }, X::Assignment::RO, 'nor an object';
}

# Nil stored into a container that the store creates.
{
    my $v;
    $v[2] = Nil;
    is-deeply $v, [Any, Any, Any], 'Nil resets the element of a new Array';
    my $h;
    $h<a> = Nil;
    is-deeply $h, {a => Any}, 'and of a new Hash';
    my $s;
    $s[0, 1] = Nil, 1;
    is-deeply $s, [Any, 1], 'and in a slice';
}

# :delete of what cannot be removed is a Failure.
{
    my $l = (1, 2);
    my $r = $l[0]:delete;
    is $r.^name, 'Failure', 'of a List';
    is $r.exception.message, 'Can not remove elements from a List', 'the message';
    is ($l[0]:delete) // 'none', 'none', 'which // handles';
    dies-ok { $l[0]:delete; 1 }, 'and dies unhandled';
    my %m := Map.new((a => 1));
    my $m = %m<a>:delete;
    is $m.^name, 'Failure', 'of a Map';
    $m.so;
}

# No STORE takes an undefined list.
throws-like 'my %s is SetHash = Int', X::Assignment::RO, 'a SetHash';
throws-like 'my %s is Bag = Nil', X::Assignment::RO, 'a Bag';

# A quant hash is one element of a shaped array.
{
    my @s[3] = 1, 2, 3;
    @s (-)= (1,);
    is-deeply @s[0], set(2, 3), 'a shaped array';
}
