use Test;

# The levels that a multi-dimensional store makes have the element type (#26085)

plan 23;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my Array[Int] @n; @n[1;0] = 1; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int], Array[Int].new(1))', 'my Array[Int] @n; @n[1;0] = 1; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0;0] = 1; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0;0] = 1; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0;0]++; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0;0]++; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0;0] += 3; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(3))', 'my Array[Int] @n; @n[0;0] += 3; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0;0,1] = 3,4; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(3, 4))', 'my Array[Int] @n; @n[0;0,1] = 3,4; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0,1;0] = 3,4; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(3), Array[Int].new(4))', 'my Array[Int] @n; @n[0,1;0] = 3,4; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; try { @n[0;0] = "s" }; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new()', 'my Array[Int] @n; try { @n[0;0] = "s" }; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Array[Int]] @n; @n[1;0;1] = 1; out @n.raku;
    is @out.join('~'), 'Array[Array[Array[Int]]].new(Array[Array[Int]], Array[Array[Int]].new(Array[Int].new(Int, 1)))', 'my Array[Array[Int]] @n; @n[1;0;1] = 1; say @n.raku';
}

{
    @out = ();
    my Hash[Int] %n; %n{"a";"b"} = 1; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :b(1))))', 'my Hash[Int] %n; %n{"a";"b"} = 1; say %n.raku';
}

{
    @out = ();
    my Hash[Int,Int] %n; %n{"a";3} = 1; out %n.raku;
    is @out.join('~'), '(my Hash[Int,Int] % = :a($(my Int %{Int} = 3 => 1)))', 'my Hash[Int,Int] %n; %n{"a";3} = 1; say %n.raku';
}

{
    @out = ();
    my Array @n; @n[0;0] = 1; out @n.raku;
    is @out.join('~'), 'Array[Array].new($[1])', 'my Array @n; @n[0;0] = 1; say @n.raku';
}

{
    @out = ();
    my Hash %n; %n{"x";"a"} = 1; out %n.raku;
    is @out.join('~'), '(my Hash % = :x(${:a(1)}))', 'my Hash %n; %n{"x";"a"} = 1; say %n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0][0] = 1; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0][0] = 1; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; my $x := @n[0;0]; $x = 4; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(4))', 'my Array[Int] @n; my $x := @n[0;0]; $x = 4; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; sub f($x is rw) { $x = 4 }; f(@n[0;0]); out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(4))', 'my Array[Int] @n; sub f($x is rw) { $x = 4 }; f(@n[0;0]); say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0;0] //= 4; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(4))', 'my Array[Int] @n; @n[0;0] //= 4; say @n.raku';
}

{
    @out = ();
    my class C { has Array[Int] @.n }; my $o = C.new; $o.n[0;1] = 2; out $o.n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(Int, 2))', 'my class C { has Array[Int] @.n }; my $o = C.new; $o.n[0;1] = 2; say $o.n.raku';
}

{
    @out = ();
    my class C { has Array[Int] @!n; method m { @!n[0;1] = 2; out @!n.raku } }; C.new.m;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(Int, 2))', 'my class C { has Array[Int] @!n; method m { @!n[0;1] = 2; say @!n.raku } }; C.new.m';
}

{
    @out = ();
    my Array[Int] $n; $n[0] = 1; out $n.raku;
    is @out.join('~'), 'Array[Int].new(1)', 'my Array[Int] $n; $n[0] = 1; say $n.raku';
}

{
    @out = ();
    my Array[Int] @n; for 0,1 { @n[$_;$_] = $_ }; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(0), Array[Int].new(Int, 1))', 'my Array[Int] @n; for 0,1 { @n[$_;$_] = $_ }; say @n.raku';
}

{
    @out = ();
    my Int @n; try { @n[0;0] = 1 }; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Int @n; try { @n[0;0] = 1 }; say $!.^name';
}

{
    @out = ();
    my Str @n; try { @n[0;0] = "a" }; out $!.^name; out @n;
    is @out.join('~'), 'X::TypeCheck::Assignment~[]', 'my Str @n; try { @n[0;0] = "a" }; say $!.^name; say @n';
}

{
    @out = ();
    my $n = Array[Array[Int]].new; $n[0;0] = 1; out $n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1))', 'my $n = Array[Array[Int]].new; $n[0;0] = 1; say $n.raku';
}
