use Test;

# A refused element store leaves an undefined typed variable as it was, keeps
# the elements stored before the refused one, and a typed array's holes are of
# its element type (#24990).
plan 25;

{ my Array[Int] $a; try $a[0] = "x"; is $a.raku, 'Array[Int]', '$a[0] = "x"' }
{ my Hash[Int] $h; try $h<a> = "x"; is $h.raku, 'Hash[Int]', '$h<a> = "x"' }
{ my Array[Int] $a; try $a[0] ~= "x"; is $a.raku, 'Array[Int]', '$a[0] ~= "x"' }
{ my Array[Str] $a; try $a[0]++; is $a.raku, 'Array[Str]', '$a[0]++' }
{ my Array[Int] $a; try $a[0][1] = "x"; is $a.raku, 'Array[Int]', '$a[0][1] = "x"' }
{ my Hash[Int] $h; try $h<a><b> = "x"; is $h.raku, 'Hash[Int]', '$h<a><b> = "x"' }
{ my Hash[Int,Int] $h; try $h{"a"} = 1; is $h.raku, 'Hash[Int,Int]', 'a refused key' }
{
    my Array[Int] $a;
    my &store = { $a[0] = "x" };
    try store();
    is $a.raku, 'Array[Int]', 'a store in a closure';
    $a[0] = 1;
    is-deeply $a[0], 1, 'a later store makes the container';
    try $a[1] = "x";
    is $a.elems, 1, 'a refused store into it changes nothing';
}
{
    my class C {
        has Array[Int] $.a is rw;
        has Hash[Int] $.h is rw;
        method store { try $!a[0] = "x"; $!a.raku }
    }
    is C.new.store, 'Array[Int]', '$!a[0] = "x"';
    my $c = C.new;
    try $c.a[0] = "x";
    is $c.a.raku, 'Array[Int]', '$c.a[0] = "x"';
    try $c.h<x> = "x";
    is $c.h.raku, 'Hash[Int]', '$c.h<x> = "x"';
    $c.a[2] = 5;
    is $c.a.raku, 'Array[Int].new(Int, Int, 5)', '$c.a[2] = 5';
}

{ my Array[Int] $a; try $a[0,1] = 1,"x"; is $a.raku, 'Array[Int].new(1)', 'a slice stores up to the refused item' }
{ my Array[Int] $a .= new; try $a[0,1] = 1,"x"; is $a.raku, 'Array[Int].new(1)', '... of an existing array' }
{
    my Array[Int] $a .= new;
    throws-like { $a[0,1] = 1,"x" }, X::TypeCheck::Assignment, '... and throws';
}
{ my Int @a; try @a[0,1] = 1,"x"; is-deeply @a.elems, 1, '... of an @ variable' }
{ my Hash[Int] $h; try $h<a b> = 1,"x"; is-deeply $h.keys.List, ("a",), '... of a hash' }

{ my Array[Int] $a; $a[2] = 5; is $a.raku, 'Array[Int].new(Int, Int, 5)', 'the holes of a new array' }
{ my Array[Int] $a; $a[1,3] = 5,6; is $a.raku, 'Array[Int].new(Int, 5, Int, 6)', '... of a slice' }
{ my Array[Int] $a; $a[2]++; is $a.raku, 'Array[Int].new(Int, Int, 1)', '... of an increment' }
{ my Int @a; my $r = @a; $r[2] = 5; is @a.raku, 'Array[Int].new(Int, Int, 5)', '... through a scalar' }
{ my @x = Array[Int].new,; @x[0][2] = 1; is @x[0].raku.subst('$', ''), 'Array[Int].new(Int, Int, 1)', '... of a nested array' }
{ my sub f(Array[Int] $p) { $p[2] = 1; $p.raku }; is f(Array[Int].new), 'Array[Int].new(Int, Int, 1)', '... of a parameter' }
