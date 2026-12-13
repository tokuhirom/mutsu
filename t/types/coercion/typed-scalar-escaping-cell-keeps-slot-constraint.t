use Test;

# A typed scalar's container leaves its slot at an escape point -- an `is rw`
# argument, a List alias -- and the cell it leaves in checks every later
# store. The cell's constraint is the declaring slot's (ADR-21148 stage 1),
# so an untyped scalar never picks up a same-named typed one's constraint,
# and a typed one keeps its own however it is reached.

sub set-rw($p is rw, $v) { $p = $v }
{
    my Int $x = 1;
    set-rw($x, 5);
    is $x, 5, 'rw arg into a typed Int scalar';
    throws-like { set-rw($x, "s") }, X::TypeCheck::Assignment, 'rw arg keeps Int';
    is $x.VAR.of.^name, 'Int', '.VAR.of after rw escape';
}
class Point { has $.x }
{
    my Point $p = Point.new(:x(1));
    set-rw($p, Point.new(:x(2)));
    is $p.x, 2, 'rw arg into a user-typed scalar';
    throws-like { set-rw($p, 42) }, X::TypeCheck::Assignment, 'rw arg keeps Point';
}
{
    my Int $y = 1;
    sub inner() {
        my $y = 'untyped';
        set-rw($y, 'still fine');
        $y
    }
    is inner(), 'still fine', 'an untyped inner same-named scalar takes no outer constraint';
}
{
    my Str $s = 'a';
    for ($s,) -> $e is rw { $e = 'b' }
    is $s, 'b', 'List alias writes through';
    throws-like { for ($s,) -> $e is rw { $e = 3 } }, X::TypeCheck::Assignment, 'List alias keeps Str';
}
{
    my int $n = 3;
    set-rw($n, 7);
    is $n, 7, 'rw arg into a native int';
}
{
    my $u = 1;
    set-rw($u, 'x');
    is $u, 'x', 'untyped scalar takes anything through rw';
}

{
    my Int $z = 1;
    sub bump-through-list() {
        my $z = 'text';
        for ($z,) -> $e is rw { $e = 'other' }
        $z
    }
    is bump-through-list(), 'other', 'an untyped inner List alias takes no outer constraint';
}
{
    my Rat $r = 1.5;
    set-rw($r, 2.5);
    is $r.VAR.of.^name, 'Rat', 'the rw-escaped cell still reports its of';
    throws-like { set-rw($r, 'x') }, X::TypeCheck::Assignment, 'and refuses a Str';
}

{
    # A `.map` / `.grep` block runs in the consuming frame's env: its own
    # untyped `my $name` must not drop the enclosing `my Point $name`'s type.
    sub map-shadow() {
        my Point $name = Point.new(:x(1));
        my @x = (1, 2).map: { my $name = $_; $name };
        $name = 'not a Point';
    }
    throws-like { map-shadow() }, X::TypeCheck::Assignment,
        'a map block\'s untyped same-named my keeps the outer constraint';
    sub grep-shadow() {
        my Int $name = 1;
        my @x = (1, 2).grep: { my $name = 'x'; True };
        $name = 'not an Int';
    }
    throws-like { grep-shadow() }, X::TypeCheck::Assignment,
        'a grep block\'s untyped same-named my keeps the outer constraint';
    sub map-typed-inner() {
        my $name = 1;
        my @x = (1,).map: { my Int $name = $_; $name };
        $name = 'fine';
        $name
    }
    is map-typed-inner(), 'fine', 'a map block\'s typed my leaves no constraint behind';
}

done-testing;
