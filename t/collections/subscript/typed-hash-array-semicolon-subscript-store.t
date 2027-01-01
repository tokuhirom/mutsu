use Test;

# A multi-dimensional store checks each value against the element type of the container it goes into, and a refused one leaves no empty level behind.

plan 80;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my Hash[Int] %n; try %n{"a";"b"} = 1.5; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] %)', 'my Hash[Int] %n; try %n{"a";"b"} = 1.5; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a";"b"} = 5; out $!.^name; out %n.raku;
    is @out.join('~'), 'Nil~(my Hash[Int] % = :a($(my Int % = :b(5))))', 'my Hash[Int] %n; try %n{"a";"b"} = 5; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a";("b", "c")} = 1, "x"; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Hash[Int] %n; try %n{"a";("b", "c")} = 1, "x"; say $!.^name';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a","b";"c"} = 1, "x"; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Hash[Int] %n; try %n{"a","b";"c"} = 1, "x"; say $!.^name';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a";"b"} += 1.5; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] %)', 'my Hash[Int] %n; try %n{"a";"b"} += 1.5; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Array[Int] @n; try @n[0;0] = "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new()', 'my Array[Int] @n; try @n[0;0] = "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; try @n[0;0, 1] = 1, "x"; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Array[Int] @n; try @n[0;0, 1] = 1, "x"; say $!.^name';
}

{
    @out = ();
    my Array[Int] @n; try @n[0;*-1] = "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new()', 'my Array[Int] @n; try @n[0;*-1] = "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0;0,1] = 1, 2; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1, 2))', 'my Array[Int] @n; @n[0;0,1] = 1, 2; say @n.raku';
}

{
    @out = ();
    my Hash[Int] %n; %n<a><b> = 1; try %n{"a";"c"} = "x"; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] % = :a($(my Int % = :b(1))))', 'my Hash[Int] %n; %n<a><b> = 1; try %n{"a";"c"} = "x"; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; %n<a><b> = 1; try %n{"a";<c>} = "x"; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] % = :a($(my Int % = :b(1))))', 'my Hash[Int] %n; %n<a><b> = 1; try %n{"a";<c>} = "x"; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; %n<a><b> = 1; try %n{"a";"b"} = "x"; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] % = :a($(my Int % = :b(1))))', 'my Hash[Int] %n; %n<a><b> = 1; try %n{"a";"b"} = "x"; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; %n<a><b> = 1; try %n{"a";*} = "x"; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] % = :a($(my Int % = :b(1))))', 'my Hash[Int] %n; %n<a><b> = 1; try %n{"a";*} = "x"; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0][0] = 1; try @n[0;0] = "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0][0] = 1; try @n[0;0] = "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0][0] = 1; try @n[0;*] = "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0][0] = 1; try @n[0;*] = "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0][0] = 1; try @n[*;0] = "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0][0] = 1; try @n[*;0] = "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[0][0] = 1; try @n[0;0] ~= "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; @n[0][0] = 1; try @n[0;0] ~= "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Hash[Hash[Int]] %n; try %n{"b";"a"} = 1; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Hash[Int]] %)', 'my Hash[Hash[Int]] %n; try %n{"b";"a"} = 1; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Hash[Int]] %n; try %n{"b";"a";"c"} = 1; out $!.^name; out %n.raku;
    is @out.join('~'), 'Nil~(my Hash[Hash[Int]] % = :b($(my Hash[Int] % = :a($(my Int % = :c(1))))))', 'my Hash[Hash[Int]] %n; try %n{"b";"a";"c"} = 1; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Hash[Int]] %n; try %n{"b";"a";"c"} = "x"; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Hash[Int]] %)', 'my Hash[Hash[Int]] %n; try %n{"b";"a";"c"} = "x"; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Array[Array[Int]] @n; try @n[0;0;0] = "x"; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Array[Int]]].new()', 'my Array[Array[Int]] @n; try @n[0;0;0] = "x"; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Array[Array[Int]] @n; try @n[0;0;0,1] = 1,"x"; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Array[Array[Int]] @n; try @n[0;0;0,1] = 1,"x"; say $!.^name';
}

{
    @out = ();
    my Array[Array[Int]] @n; try @n[0;0] = 1; out $!.^name; out @n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Array[Int]]].new()', 'my Array[Array[Int]] @n; try @n[0;0] = 1; say $!.^name; say @n.raku';
}

{
    @out = ();
    my Int %h; my $x = {a => %h}; try $x{"a";"b"} = "x"; out $!.^name; out %h;
    is @out.join('~'), 'X::TypeCheck::Assignment~{}', 'my Int %h; my $x = {a => %h}; try $x{"a";"b"} = "x"; say $!.^name; say %h';
}

{
    @out = ();
    my Int %h; my %x = a => %h; try %x{"a";"b"} = "x"; out $!.^name; out %x;
    is @out.join('~'), 'X::TypeCheck::Assignment~{a => {}}', 'my Int %h; my %x = a => %h; try %x{"a";"b"} = "x"; say $!.^name; say %x';
}

{
    @out = ();
    my Int @h; my @x = [@h,]; try @x[0;0] = "x"; out $!.^name; out @x.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~[Array[Int].new(),]', 'my Int @h; my @x = [@h,]; try @x[0;0] = "x"; say $!.^name; say @x.raku';
}

{
    @out = ();
    my Int @h; my @x := (@h,); try @x[0;0,1] = 1,"x"; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Int @h; my @x := (@h,); try @x[0;0,1] = 1,"x"; say $!.^name;';
}

{
    @out = ();
    my Int @h; my @x := (@h,); try @x[0;0]++; out $!.^name; out @x.raku;
    is @out.join('~'), 'Nil~(Array[Int].new(1),)', 'my Int @h; my @x := (@h,); try @x[0;0]++; say $!.^name; say @x.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a";"b"} = Nil; out $!.^name; out %n.raku;
    is @out.join('~'), 'Nil~(my Hash[Int] % = :a($(my Int % = :b(Int))))', 'my Hash[Int] %n; try %n{"a";"b"} = Nil; say $!.^name; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try { %n{"a";"b"}.push(1) }; out $!.^name; out %n.raku;
    is @out.join('~'), 'X::Immutable~(my Hash[Int] %)', 'my Hash[Int] %n; try { %n{"a";"b"}.push(1) }; say $!.^name; say %n.raku';
}

{
    @out = ();
    my class H1 { has Array[Int] @.n is rw }; my $o = H1.new; try $o.n[0;0] = "x"; out $!.^name; out $o.n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new()', 'my class H1 { has Array[Int] @.n is rw }; my $o = H1.new; try $o.n[0;0] = "x"; say $!.^name; say $o.';
}

{
    @out = ();
    my class H2 { has Hash[Int] %.n is rw }; my $o = H2.new; try $o.n{"a";"b"} = "x"; out $!.^name; out $o.n.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] %)', 'my class H2 { has Hash[Int] %.n is rw }; my $o = H2.new; try $o.n{"a";"b"} = "x"; say $!.^name; say ';
}

{
    @out = ();
    my class H3 { has Array[Int] @.n is rw }; my $o = H3.new; $o.n[0;0] = 4; out $o.n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(4))', 'my class H3 { has Array[Int] @.n is rw }; my $o = H3.new; $o.n[0;0] = 4; say $o.n.raku';
}

{
    @out = ();
    my class H4 { has Hash[Int] %.n is rw }; my $o = H4.new; $o.n{"a";"b"} = 3; out $o.n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :b(3))))', 'my class H4 { has Hash[Int] %.n is rw }; my $o = H4.new; $o.n{"a";"b"} = 3; say $o.n.raku';
}

{
    @out = ();
    my class H5 { has Array[Int] @!n; method t { try @!n[0;0] = "x"; out $!.^name; @!n.raku } }; out H5.new.t;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new()', 'my class H5 { has Array[Int] @!n; method t { try @!n[0;0] = "x"; say $!.^name; @!n.raku } }; say H5.';
}

{
    @out = ();
    my class H6 { has Array[Int] @!n; method t { try @!n[0;0,1] = 1,"x"; out $!.^name; @!n.raku } }; out H6.new.t;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new(Array[Int].new(1))', 'my class H6 { has Array[Int] @!n; method t { try @!n[0;0,1] = 1,"x"; say $!.^name; @!n.raku } }; say';
}

{
    @out = ();
    my class H7 { has Hash[Int] %!n; method t { try %!n{"a";"b"} = "x"; out $!.^name; %!n.raku } }; out H7.new.t;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Hash[Int] %)', 'my class H7 { has Hash[Int] %!n; method t { try %!n{"a";"b"} = "x"; say $!.^name; %!n.raku } }; say ';
}

{
    @out = ();
    sub f(Array[Int] @n) { try @n[0;0,1] = 1,"x"; out $!.^name; @n.raku }; my Array[Int] @a; out f(@a);
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new(Array[Int].new(1))', 'sub f(Array[Int] @n) { try @n[0;0,1] = 1,"x"; say $!.^name; @n.raku }; my Array[Int] @a; say f(@a)';
}

{
    @out = ();
    my Int @a; try @a[0;0] = 1; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Int].new()', 'my Int @a; try @a[0;0] = 1; say $!.^name; say @a.raku';
}

{
    @out = ();
    my Int @a; try @a[0;0,1] = 1, 2; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Int].new()', 'my Int @a; try @a[0;0,1] = 1, 2; say $!.^name; say @a.raku';
}

{
    @out = ();
    my Int %a; try %a{"a";"b"} = 1; out $!.^name; out %a.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~(my Int %)', 'my Int %a; try %a{"a";"b"} = 1; say $!.^name; say %a.raku';
}

{
    @out = ();
    my Array[Int] @n; try @n[0;0,1] = 1, "x"; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1))', 'my Array[Int] @n; try @n[0;0,1] = 1, "x"; say @n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a";("b", "c")} = 1, "x"; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :b(1))))', 'my Hash[Int] %n; try %n{"a";("b", "c")} = 1, "x"; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a","b";"c"} = 1, "x"; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :c(1))))', 'my Hash[Int] %n; try %n{"a","b";"c"} = 1, "x"; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a","b";"c","d"} = 1, 2, 3, "x"; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :c(1), :d(2))), :b($(my Int % = :c(3))))', 'my Hash[Int] %n; try %n{"a","b";"c","d"} = 1, 2, 3, "x"; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a","b";"c","d"} = 1, "y", 3, "x"; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :c(1))))', 'my Hash[Int] %n; try %n{"a","b";"c","d"} = 1, "y", 3, "x"; say %n.raku';
}

{
    @out = ();
    my Array[Int] @n; try @n[0,1;0,1] = "x", 2; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new()', 'my Array[Int] @n; try @n[0,1;0,1] = "x", 2; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; try @n[0,1;0,1] = 1,2,"x"; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int].new(1, 2))', 'my Array[Int] @n; try @n[0,1;0,1] = 1,2,"x"; say @n.raku';
}

{
    @out = ();
    my @a; try @a[0;1].foo = 1; out @a.raku;
    is @out.join('~'), '[]', 'my @a; try @a[0;1].foo = 1; say @a.raku';
}

{
    @out = ();
    my Array[Int] @n; try @n[3;1,2] = "x", 2; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new()', 'my Array[Int] @n; try @n[3;1,2] = "x", 2; say @n.raku';
}

{
    @out = ();
    my Array[Int] @n; @n[3][0]=1; try @n[1;1,2] = "x", 2; out @n.raku; out @n[1]:exists;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int], Array[Int], Array[Int], Array[Int].new(1))~False', 'my Array[Int] @n; @n[3][0]=1; try @n[1;1,2] = "x", 2; say @n.raku; say @n[1]:exists';
}

{
    @out = ();
    my Array[Int] @n; @n[1][0]=1; try @n[1;1,2] = "x", 2; out @n.raku;
    is @out.join('~'), 'Array[Array[Int]].new(Array[Int], Array[Int].new(1))', 'my Array[Int] @n; @n[1][0]=1; try @n[1;1,2] = "x", 2; say @n.raku';
}

{
    @out = ();
    my Array[Array[Int]] @n; try @n[1;1;2,3] = "x", 2; out @n.raku;
    is @out.join('~'), 'Array[Array[Array[Int]]].new()', 'my Array[Array[Int]] @n; try @n[1;1;2,3] = "x", 2; say @n.raku';
}

{
    @out = ();
    my Hash[Hash[Int]] %n; try %n{"a";"b";"c","d"} = "x", 2; out %n.raku;
    is @out.join('~'), '(my Hash[Hash[Int]] %)', 'my Hash[Hash[Int]] %n; try %n{"a";"b";"c","d"} = "x", 2; say %n.raku';
}

{
    @out = ();
    my Hash[Hash[Int]] %n; try %n{"a";"b","e";"c"} = 2, "x"; out %n.raku;
    is @out.join('~'), '(my Hash[Hash[Int]] % = :a($(my Hash[Int] % = :b($(my Int % = :c(2))))))', 'my Hash[Hash[Int]] %n; try %n{"a";"b","e";"c"} = 2, "x"; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; try %n{"a";"b"} = Nil; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :b(Int))))', 'my Hash[Int] %n; try %n{"a";"b"} = Nil; say %n.raku';
}

{
    @out = ();
    my Hash[Int] %n; %n{"a";"b","c"} = 1; out %n.raku;
    is @out.join('~'), '(my Hash[Int] % = :a($(my Int % = :b(1), :c(Int))))', 'my Hash[Int] %n; %n{"a";"b","c"} = 1; say %n.raku';
}

{
    @out = ();
    my Hash[Str] %n; %n{"a";"b","c"} = "1"; out %n.raku;
    is @out.join('~'), '(my Hash[Str] % = :a($(my Str % = :b("1"), :c(Str))))', 'my Hash[Str] %n; %n{"a";"b","c"} = "1"; say %n.raku';
}

{
    @out = ();
    my @a; @a[3] = 1; try @a[1;(0,-1)] = 5,6; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[Any, [5], Any, 1]', 'my @a; @a[3] = 1; try @a[1;(0,-1)] = 5,6; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a; @a[3] = 1; try @a[1;-1] = 5; out $!.^name; out @a.raku; out @a[1]:exists;
    is @out.join('~'), 'X::OutOfRange~[Any, Any, Any, 1]~False', 'my @a; @a[3] = 1; try @a[1;-1] = 5; say $!.^name; say @a.raku; say @a[1]:exists';
}

{
    @out = ();
    my @a; try @a[1;2;-1] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[]', 'my @a; try @a[1;2;-1] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a = [[1,2],],; try @a[0;0;-1] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[[[1, 2],],]', 'my @a = [[1,2],],; try @a[0;0;-1] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a; @a[0;*-1;*-1] = 5; out @a.raku;
    is @out.join('~'), '[[[5],],]', 'my @a; @a[0;*-1;*-1] = 5; say @a.raku';
}

{
    @out = ();
    my @a; @a[*-0;0] = 5; out @a.raku;
    is @out.join('~'), '[[5],]', 'my @a; @a[*-0;0] = 5; say @a.raku';
}

{
    @out = ();
    my %h; %h<a>[0;*-1] = 5; out %h.raku;
    is @out.join('~'), '{:a($[[5],])}', 'my %h; %h<a>[0;*-1] = 5; say %h.raku';
}

{
    @out = ();
    my $x; $x[0;*-1] = 5; out $x.raku;
    is @out.join('~'), '$[[5],]', 'my $x; $x[0;*-1] = 5; say $x.raku';
}

{
    @out = ();
    my array[int] @a; try @a[0;0,1] = 5,"x"; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[array[int]].new()', 'my array[int] @a; try @a[0;0,1] = 5,"x"; say $!.^name; say @a.raku';
}

{
    @out = ();
    my Array[Int:D] @a; try @a[0;0,1] = 5,Nil; out $!.^name;
    is @out.join('~'), 'X::TypeCheck::Assignment', 'my Array[Int:D] @a; try @a[0;0,1] = 5,Nil; say $!.^name';
}

{
    @out = ();
    my Hash[Int,Str] %a; %a{"a";"x","y"} = 5,6; out %a.raku;
    is @out.join('~'), '(my Hash[Int,Str] % = :a($(my Int %{Str} = :x(5), :y(6))))', 'my Hash[Int,Str] %a; %a{"a";"x","y"} = 5,6; say %a.raku';
}

{
    @out = ();
    my Hash[Int,Int] %a; try %a{"a";"x"} = 5; out $!.^name; out %a.raku;
    is @out.join('~'), 'X::TypeCheck::Binding::Parameter~(my Hash[Int,Int] %)', 'my Hash[Int,Int] %a; try %a{"a";"x"} = 5; say $!.^name; say %a.raku';
}

{
    @out = ();
    my Hash[Int,Int] %a; %a{"a";1} = 5; out %a.raku;
    is @out.join('~'), '(my Hash[Int,Int] % = :a($(my Int %{Int} = 1 => 5)))', 'my Hash[Int,Int] %a; %a{"a";1} = 5; say %a.raku';
}

{
    @out = ();
    my @a; try @a[0;*-1] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'Nil~[[5],]', 'my @a; try @a[0;*-1] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a; try @a[0;0,*-1] = 5,6; out $!.^name; out @a.raku;
    is @out.join('~'), 'Nil~[[6],]', 'my @a; try @a[0;0,*-1] = 5,6; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a=[1],; try @a[0;*-3] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[[1],]', 'my @a=[1],; try @a[0;*-3] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a=[1],; try @a[0;(*-3,0)] = 5,6; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[[1],]', 'my @a=[1],; try @a[0;(*-3,0)] = 5,6; say $!.^name; say @a.raku';
}

{
    @out = ();
    my Array[Int] @a; try @a[0;*-1] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'Nil~Array[Array[Int]].new(Array[Int].new(5))', 'my Array[Int] @a; try @a[0;*-1] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my Array[Int] @a; try @a[0;*-1] = "x"; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Array[Array[Int]].new()', 'my Array[Int] @a; try @a[0;*-1] = "x"; say $!.^name; say @a.raku';
}

{
    @out = ();
    my Array[Int] @a; try @a[0;-1] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~Array[Array[Int]].new()', 'my Array[Int] @a; try @a[0;-1] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a; my $i = -1; try @a[0;$i] = 5; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[]', 'my @a; my $i = -1; try @a[0;$i] = 5; say $!.^name; say @a.raku';
}

{
    @out = ();
    my @a; my $i = -1; try @a[0;(0,$i)] = 5,6; out $!.^name; out @a.raku;
    is @out.join('~'), 'X::OutOfRange~[[5],]', 'my @a; my $i = -1; try @a[0;(0,$i)] = 5,6; say $!.^name; say @a.raku';
}
