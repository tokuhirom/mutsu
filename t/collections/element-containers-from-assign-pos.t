use Test;

# `ASSIGN-POS` and `ASSIGN-KEY` answer the container of the element they stored
# into (#25071).

plan 24;

{
    my @a; my $r := @a.ASSIGN-POS(0, 6); $r = 7;
    is-deeply @a, [7], 'a bind to ASSIGN-POS is the element';
    my %h; my $s := %h.ASSIGN-KEY("a", 6); $s = 7;
    is-deeply %h, {a => 7}, 'a bind to ASSIGN-KEY is the entry';
    my \t = @a.ASSIGN-POS(1, 6); t = 8;
    is-deeply @a, [7, 8], 'a term is the element';
    my $copy = @a.ASSIGN-POS(0, 1); $copy = 5;
    is-deeply @a, [1, 8], 'an assignment copies';
}
{
    sub set($x is rw) { $x = 9 }
    class C { method m($x is rw) { $x = 7 } }
    my @a; set(@a.ASSIGN-POS(0, 6));
    is-deeply @a, [9], 'an is rw parameter';
    my %h; set(%h.ASSIGN-KEY("a", 6));
    is-deeply %h, {a => 9}, 'an is rw parameter and a hash';
    C.m(@a.ASSIGN-POS(1, 6));
    is-deeply @a, [9, 7], 'an is rw parameter of a method';
    -> $x is raw { $x = 3 }(@a.ASSIGN-POS(0, 6));
    is-deeply @a, [3, 7], 'an is raw parameter of a block';
}
{
    my @a;
    given @a.ASSIGN-POS(0, 6) { $_ = 7 }
    is-deeply @a, [7], 'a topic of given';
    for @a.ASSIGN-POS(1, 6) { $_ = 8 }
    is-deeply @a, [7, 8], 'a topic of for';
    with @a.ASSIGN-POS(2, 6) { $_ = 9 }
    is-deeply @a, [7, 8, 9], 'a topic of with';
}
{
    my @a = 1, 2;
    sub assigned is rw { @a.ASSIGN-POS(0, 6) }
    sub read is rw { @a.AT-POS(1) }
    assigned() = 7;
    read() = 8;
    is-deeply @a, [7, 8], 'the tail of an is rw routine';
    my $b := do { @a.AT-POS(0) };
    $b = 1;
    is-deeply @a, [1, 8], 'the tail of a do block';
    my $c = { @a.ASSIGN-POS(1, 6) };
    my $d := $c(); $d = 2;
    is-deeply @a, [1, 2], 'the tail of a block';
}
{
    my $a; my $r := $a.ASSIGN-POS(0, 6); $r = 7;
    is-deeply $a, [7], 'a variable with no value gets an Array';
    my @n; my $s := @n[1].ASSIGN-POS(0, 6); $s = 7;
    is-deeply @n[1], [7], 'so does an element';
    class L is Array { }
    my $l = L.new; my $t := $l.ASSIGN-POS(0, 6); $t = 7;
    is $l[0], 7, 'an object of a subclass of Array';
    class M is Hash { }
    my $m = M.new; my $u := $m.ASSIGN-KEY("k", 6); $u = 7;
    is $m<k>, 7, 'an object of a subclass of Hash';
}
{
    my Int @a; my $r := @a.ASSIGN-POS(0, 6);
    throws-like { $r = "x" }, X::TypeCheck::Assignment, 'the container has the type of the element';
    my $x = 5; my @b; @b[0] := $x;
    my $s := @b.ASSIGN-POS(0, 6); $s = 7;
    is $x, 7, 'an element bound to a variable is that variable';
    my @c; @c.ASSIGN-POS("1", 6); @c.ASSIGN-POS(0.7, 5);
    is-deeply @c, [5, 6], 'a Str and a Rat index are read as an Int';
    my $f := @c.ASSIGN-POS(-1, 6);
    isa-ok $f, Failure, 'a negative index is a Failure';
    $f.so;
    my @s[2]; my $v := @s.ASSIGN-POS(0, 6);
    dies-ok { $v = 7 }, 'a shaped array answers the value';
    class P { has $.x is rw; method ASSIGN-POS($i, $v) is rw { $!x = $v; $!x } }
    my $p = P.new; my $w := $p.ASSIGN-POS(0, 6); $w = 8;
    is $p.x, 8, 'a method of a class answers its own container';
}
