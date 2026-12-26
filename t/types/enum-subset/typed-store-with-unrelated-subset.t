use v6;
use Test;

# A typed variable or attribute whose type is a core scalar type takes the
# short store whenever no subset is declared under a core type's name. A
# subset of any other name (`Positive` here) must not change what a store
# does, and one named like a core type must still be the type that is checked.

plan 19;

subset Positive of Int where * > 0;

# -- an unrelated subset -------------------------------------------------------

{
    my int $i = 0;
    $i = $i + 1 for ^3;
    $i += "abc".chars;
    is $i, 6, 'int: sums';
    $i = True;
    is $i.raku, '1', 'int: a Bool is stored as its integer';
}

{
    my int8 $n = 127;
    $n = $n + 1;
    is $n, -128, 'int8: still wraps';
    my uint8 $u = 255;
    $u += 1;
    is $u, 0, 'uint8: still wraps';
}

{
    my str $s = "a";
    $s = $s ~ "b";
    $s ~= "c";
    is $s, 'abc', 'str: concatenation';
    my num $x = 1e0;
    $x = $x * 2e0;
    is $x, 2e0, 'num: arithmetic';
}

{
    my Int $k = 1;
    $k = $k + 1;
    is $k, 2, 'Int: a matching value is stored';
    dies-ok { $k = "x" }, 'Int: a Str is refused';
    is $k, 2, 'Int: and the old value is kept';
    $k = Nil;
    ok $k === Int, 'Int: Nil resets to the type object';
}

{
    my Positive $p = 4;
    dies-ok { $p = -1 }, 'the subset itself is still checked';
    is $p, 4, 'the subset: and the old value is kept';
}

{
    my class C {
        has Int $.i is rw;
        has Positive $.p is rw;
        has int $.n;
        method set($v) { $!i = $v; self }
        method pos($v) { $!p = $v; self }
        method nat($v) { $!n = $v; self }
    }
    my $c = C.new;
    $c.set($_) for ^3;
    is $c.i, 2, 'Int attribute: a matching value is stored';
    dies-ok { $c.set("x") }, 'Int attribute: a Str is refused';
    is $c.i, 2, 'Int attribute: and the old value is kept';
    $c.nat($_) for 5, 6;
    is $c.n, 6, 'int attribute: stored';
    $c.pos(3);
    dies-ok { $c.pos(0) }, 'subset attribute: the subset is checked';
    is $c.p, 3, 'subset attribute: and the old value is kept';
}

# -- a subset under a native type's name ----------------------------------------

# In a unit of its own, away from Test's own `str` variables.
is-deeply EVAL(q:to/CODE/), (5, 5, True, 5), 'subset str of Int: what the stores check';
    my subset str of Any where { $_ ~~ Int };
    my str $x = 4;
    $x = 5;
    my $before = $x;
    my $refused = !(try { $x = "b"; True });
    my sub f() { my str $y = 4; $y = $y + 1; $y }
    ($before, $x, $refused, f());
    CODE
