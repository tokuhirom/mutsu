use Test;

# A slice store into a variable that holds a type object makes an Array there.

plan 35;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my class O {}; my $r = O; $r[^2] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my class O {}; my $r = O; $r[^2] = 1, 2; say $r.raku';
}

{
    @out = ();
    my class O {}; my $r = O; $r<a b> = 1, 2; out $r.raku;
    is @out.join('~'), '${:a(1), :b(2)}', 'my class O {}; my $r = O; $r<a b> = 1, 2; say $r.raku';
}

{
    @out = ();
    my class O {}; my $r = O; $r[0,1] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my class O {}; my $r = O; $r[0,1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my class O {}; my $r = O; $r[1] = 1; out $r.raku;
    is @out.join('~'), '$[Any, 1]', 'my class O {}; my $r = O; $r[1] = 1; say $r.raku';
}

{
    @out = ();
    my class O {}; my $r = O; $r<a> = 1; out $r.raku;
    is @out.join('~'), '${:a(1)}', 'my class O {}; my $r = O; $r<a> = 1; say $r.raku';
}

{
    @out = ();
    my Any $r; $r[^2] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my Any $r; $r[^2] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r; $r[^2] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my $r; $r[^2] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r; $r<a b> = 1, 2; out $r.raku;
    is @out.join('~'), '${:a(1), :b(2)}', 'my $r; $r<a b> = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r[^2] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my $r = Int; $r[^2] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r[1] = 1; out $r.raku;
    is @out.join('~'), '$[Any, 1]', 'my $r = Int; $r[1] = 1; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r<a> = 1; out $r.raku;
    is @out.join('~'), '${:a(1)}', 'my $r = Int; $r<a> = 1; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r<a b> = 1,2; out $r.raku;
    is @out.join('~'), '${:a(1), :b(2)}', 'my $r = Int; $r<a b> = 1,2; say $r.raku';
}

{
    @out = ();
    my Int $r; try $r[^2] = 1, 2; out $!.^name; out $r.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Int', 'my Int $r; try $r[^2] = 1, 2; say $!.^name; say $r.raku';
}

{
    @out = ();
    my Int $r; try $r[1] = 1; out $!.^name; out $r.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Int', 'my Int $r; try $r[1] = 1; say $!.^name; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r[0][1] = 1; out $r.raku;
    is @out.join('~'), '$[[Any, 1],]', 'my $r = Int; $r[0][1] = 1; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r[0,1][0] = 1; out $r.raku;
    is @out.join('~'), '$[1]', 'my $r = Int; $r[0,1][0] = 1; say $r.raku';
}

{
    @out = ();
    my $r = Int; $r.push(1); out $r.raku;
    is @out.join('~'), '$[1]', 'my $r = Int; $r.push(1); say $r.raku';
}

{
    @out = ();
    my Int $r; try $r[0,1] = 1, 2; out $!.^name; out $r.raku;
    is @out.join('~'), 'X::TypeCheck::Assignment~Int', 'my Int $r; try $r[0,1] = 1, 2; say $!.^name; say $r.raku';
}

{
    @out = ();
    my $r = Array; $r[0,1] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my $r = Array; $r[0,1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Array[Int]; $r[0,1] = 1, 2; out $r.raku;
    is @out.join('~'), 'Array[Int].new(1, 2)', 'my $r = Array[Int]; $r[0,1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Hash; $r[0,1] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my $r = Hash; $r[0,1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Hash; $r[1] = 1; out $r.raku;
    is @out.join('~'), '$[Any, 1]', 'my $r = Hash; $r[1] = 1; say $r.raku';
}

{
    @out = ();
    my $r = SetHash; try $r[0,1] = 1, 2; out $!.^name; out $r.raku;
    is @out.join('~'), 'Nil~$[1, 2]', 'my $r = SetHash; try $r[0,1] = 1, 2; say $!.^name; say $r.raku';
}

{
    @out = ();
    my class O is Array {}; my $r = O; $r[0,1] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my class O is Array {}; my $r = O; $r[0,1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my class O is Hash {}; my $r = O; try $r[0,1] = 1, 2; out $!.^name;  out $r.raku;
    is @out.join('~'), 'Nil~$[1, 2]', 'my class O is Hash {}; my $r = O; try $r[0,1] = 1, 2; say $!.^name;  say $r.raku';
}

{
    @out = ();
    subset S of Int; my $r = S; $r[0,1] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'subset S of Int; my $r = S; $r[0,1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Str; $r[0..1] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, 2]', 'my $r = Str; $r[0..1] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Str; $r[*] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1]', 'my $r = Str; $r[*] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Str; $r[0,2] = 1, 2; out $r.raku;
    is @out.join('~'), '$[1, Any, 2]', 'my $r = Str; $r[0,2] = 1, 2; say $r.raku';
}

{
    @out = ();
    my $r = Pair; try $r[0,1] = 1, 2; out $!.^name; out $r.raku;
    is @out.join('~'), 'Nil~$[1, 2]', 'my $r = Pair; try $r[0,1] = 1, 2; say $!.^name; say $r.raku';
}

{
    @out = ();
    my $r = Seq; try $r[0,1] = 1, 2; out $!.^name; out $r.raku;
    is @out.join('~'), 'Nil~$[1, 2]', 'my $r = Seq; try $r[0,1] = 1, 2; say $!.^name; say $r.raku';
}

{
    @out = ();
    my $r = Range; try $r[0,1] = 1, 2; out $!.^name; out $r.raku;
    is @out.join('~'), 'Nil~$[1, 2]', 'my $r = Range; try $r[0,1] = 1, 2; say $!.^name; say $r.raku';
}

{
    @out = ();
    my $r = Int; my $q := $r; $r[0,1] = 1, 2; out $q.raku;
    is @out.join('~'), '$[1, 2]', 'my $r = Int; my $q := $r; $r[0,1] = 1, 2; say $q.raku';
}

{
    @out = ();
    sub f($r is rw) { $r[0,1] = 1, 2 }; my $q = Int; f($q); out $q.raku;
    is @out.join('~'), '$[1, 2]', 'sub f($r is rw) { $r[0,1] = 1, 2 }; my $q = Int; f($q); say $q.raku';
}

{
    @out = ();
    my $r = Int; out ($r[0,1] = 1, 2).raku;
    is @out.join('~'), '(1, 2)', 'my $r = Int; say ($r[0,1] = 1, 2).raku';
}
