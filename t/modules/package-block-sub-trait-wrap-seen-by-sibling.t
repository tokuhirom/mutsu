use Test;

# A sub declared in a `module`/`package` block and changed by a trait
# (`.wrap`, as NativeCall's `is native` binds its body) must be seen changed
# when a sibling sub of the same block calls it, not only from the block's
# own statements (Crypt::SodiumPasswordHash, Crypt::SodiumScrypt).

plan 6;

multi trait_mod:<is>(Routine $r, :$wrapme!) { $r.wrap(-> |c { "wrapped" }) }

module N {
    sub g() is wrapme { "orig" }
    sub f() { g() }
    our sub run-f() { f() }
    our sub run-g() { g() }
    is f(), "wrapped", "module block: sibling sub sees the trait's wrap";
    is g(), "wrapped", "module block: direct call sees the trait's wrap";
}
is N::run-f(), "wrapped", "module block: called from outside";

package P {
    sub g() is wrapme { "orig" }
    sub f() { g() }
    is f(), "wrapped", "package block: sibling sub sees the trait's wrap";
}

{
    sub g2() is wrapme { "orig" }
    sub f2() { g2() }
    is f2(), "wrapped", "bare block: sibling sub sees the trait's wrap";
}

# A block's own `sub h` still does not leak into a unit-level routine.
sub h { "top" }
sub uf { h() }
{
    my $x = "inner";
    my sub h { $x }
    is uf(), "top", "unit-level routine keeps seeing the unit's h";
}
