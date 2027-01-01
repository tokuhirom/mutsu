use Test;

# A method that binds a variable of the file or block around its class with `:=` (#26046).

plan 52;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); say $b; $b++; s';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g { my $q = 7; $b := $q; $b++; "$b $q $n" } }; out C.g; out "$b $n";
    is @out.join('~'), '8 8 0~8 0', 'my $n = 0; my $b := $n; my class C { method g { my $q = 7; $b := $q; $b++; "$b $q $n" } }; say C.g; ';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g($q is rw) { $b := $q; } }; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; my class C { method g($q is rw) { $b := $q; } }; my $q = 7; C.g($q); say $b;';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.new.g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.new.g($q); say $b; $b+';
}

{
    @out = ();
    my $n = 0; my $b = 1; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b = 1; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); say $b; $b++; say';
}

{
    @out = ();
    my $n = 0; my $b := $n; sub g(\x) { $b := x }; my $q = 7; g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; sub g(\\x) { $b := x }; my $q = 7; g($q); say $b; $b++; say "$b $q $n"';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $g = -> \x { $b := x }; my $q = 7; $g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; my $g = -> \\x { $b := x }; my $q = 7; $g($q); say $b; $b++; say "$b $q $n"';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); $q = 9; out $b; $n = 3; out $b;
    is @out.join('~'), '9~9', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); $q = 9; say $b;';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x; $b++; $b } }; my $q = 7; out C.g($q); out "$b $q $n";
    is @out.join('~'), '8~8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x; $b++; $b } }; my $q = 7; say C.g($q); s';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x }; method h { $b } }; my $q = 7; C.g($q); out C.h; $q++; out C.h;
    is @out.join('~'), '7~8', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x }; method h { $b } }; my $q = 7; C.g($q)';
}

{
    @out = ();
    my $n = 0; my $b := $n; role R { method g(\x) { $b := x } }; my class C does R {}; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; role R { method g(\\x) { $b := x } }; my class C does R {}; my $q = 7; C.g($q';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g { $b := 5 } }; C.g; out $b; out $n;
    is @out.join('~'), '5~0', 'my $n = 0; my $b := $n; my class C { method g { $b := 5 } }; C.g; say $b; say $n';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g { $b := $n } }; C.g; $b++; out "$b $n";
    is @out.join('~'), '1 1', 'my $n = 0; my $b := $n; my class C { method g { $b := $n } }; C.g; $b++; say "$b $n"';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { submethod BUILD(:$q is raw) { $b := $q } }; my $q = 7; C.new(:$q); out $b; out $n;
    is @out.join('~'), '7~0', 'my $n = 0; my $b := $n; my class C { submethod BUILD(:$q is raw) { $b := $q } }; my $q = 7; C.new(:$';
}

{
    @out = ();
    my $n = 0; my $b := $n; grammar G { token TOP { a { my $q = 4; $b := $q } } }; G.parse("a"); out $b; out $n;
    is @out.join('~'), '4~0', 'my $n = 0; my $b := $n; grammar G { token TOP { a { my $q = 4; $b := $q } } }; G.parse("a"); say $b;';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { my &f = { $b := x }; f() } }; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n";
    is @out.join('~'), '7~8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { my &f = { $b := x }; f() } }; my $q = 7; C.g($q)';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); my $z = 8; C.g($z); $b++; out "$b $q $n $z";
    is @out.join('~'), '9 7 0 9', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); my $z = 8; C.g(';
}

{
    @out = ();
    my @n = 1,2; my @b := @n; my class C { method g(\x) { @b := x } }; my @q = 7; C.g(@q); out @b; @b.push(1); out @b, @q, @n;
    is @out.join('~'), '[7]~[7 1][7 1][1 2]', 'my @n = 1,2; my @b := @n; my class C { method g(\\x) { @b := x } }; my @q = 7; C.g(@q); say @b; @b.pu';
}

{
    @out = ();
    my %n = a=>1; my %b := %n; my class C { method g(\x) { %b := x } }; my %q = b=>7; C.g(%q); out %b; %b<c> = 1; out %b, %q, %n;
    is @out.join('~'), '{b => 7}~{b => 7, c => 1}{b => 7, c => 1}{a => 1}', 'my %n = a=>1; my %b := %n; my class C { method g(\\x) { %b := x } }; my %q = b=>7; C.g(%q); say %b; %';
}

{
    @out = ();
    { my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n" };
    is @out.join('~'), '7~8 8 0', '{ my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); say $b; $b++;';
}

{
    @out = ();
    sub f { my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out $b; $b++; out "$b $q $n" }; f; f;
    is @out.join('~'), '7~8 8 0~7~8 8 0', 'sub f { my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); say $b;';
}

{
    @out = ();
    my class C { method g(\x) { $*b2 := x } }; my $*b2 = 1; my $q = 7; C.g($q); out $*b2;
    is @out.join('~'), '7', 'my class C { method g(\\x) { $*b2 := x } }; my $*b2 = 1; my $q = 7; C.g($q); say $*b2';
}

{
    @out = ();
    my $b; my class C { method g(\x) { $b := x } }; my $n = 1; $b := $n; my $q = 7; C.g($q); $b++; out "$b $n $q";
    is @out.join('~'), '8 1 8', 'my $b; my class C { method g(\\x) { $b := x } }; my $n = 1; $b := $n; my $q = 7; C.g($q); $b++; say "';
}

{
    @out = ();
    my class C { my $b = 1; my $c := $b; method g(\x) { $b := x }; method h { "$b $c" } }; my $q = 7; C.g($q); out C.h;
    is @out.join('~'), '7 1', 'my class C { my $b = 1; my $c := $b; method g(\\x) { $b := x }; method h { "$b $c" } }; my $q = 7; C.';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x }; sub s(\x) { $b := x }; method m(\x) { s(x) } }; my $q = 7; C.m($q); $b++; out "$b $q $n";
    is @out.join('~'), '8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x }; sub s(\\x) { $b := x }; method m(\\x) {';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $f = { $b }; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; my $f = { $b }; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q);';
}

{
    @out = ();
    my $n = 0; my $b := $n; sub f { $b }; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; sub f { $b }; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); s';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); my $z = 1; $b := $z; $b++; out "$b $q $n $z"; C.g($n); $b++; out "$b $q $n $z";
    is @out.join('~'), '2 7 0 2~1 7 1 2', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); my $z = 1; $b :';
}

{
    @out = ();
    my Int $n = 0; my Int $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); try { $b = "a" }; out $b; out $!.defined;
    is @out.join('~'), 'a~False', 'my Int $n = 0; my Int $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); try { $';
}

{
    @out = ();
    my Int $b = 0; my class C { method g(\x) { $b := x } }; my $q = "s"; try C.g($q); out $!.^name; out $b;
    is @out.join('~'), 'X::TypeCheck::Binding~0', 'my Int $b = 0; my class C { method g(\\x) { $b := x } }; my $q = "s"; try C.g($q); say $!.^name; say ';
}

{
    @out = ();
    for 1,2 { my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); $b++; out "$b $q $n" };
    is @out.join('~'), '8 8 0~8 8 0', 'for 1,2 { my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); $b++;';
}

{
    @out = ();
    for 1,2 -> $i { my $n = $i; my $b := $n; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); $b++; out "$b $q $n" };
    is @out.join('~'), '8 8 1~8 8 2', 'for 1,2 -> $i { my $n = $i; my $b := $n; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q)';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $o = my class { method g(\x) { $b := x } }; my $q = 7; $o.g($q); $b++; out "$b $q $n";
    is @out.join('~'), '8 8 0', 'my $n = 0; my $b := $n; my $o = my class { method g(\\x) { $b := x } }; my $q = 7; $o.g($q); $b++; sa';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g { $b := $n; $b = 4 } }; C.g; out "$b $n";
    is @out.join('~'), '4 4', 'my $n = 0; my $b := $n; my class C { method g { $b := $n; $b = 4 } }; C.g; say "$b $n"';
}

{
    @out = ();
    my @n = 1,2; my @b := @n; my class C { method g(\x) { @b := x }; method h { @b.elems } }; my @q = 7; C.g(@q); @b.push(1); out C.h; out @b, @q, @n;
    is @out.join('~'), '2~[7 1][7 1][1 2]', 'my @n = 1,2; my @b := @n; my class C { method g(\\x) { @b := x }; method h { @b.elems } }; my @q = 7;';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { multi method g(Int \x) { $b := x }; multi method g(Str \x) { $b := x } }; my $q = "a"; C.g($q); $b ~= "b"; out "$b $q $n";
    is @out.join('~'), 'ab ab 0', 'my $n = 0; my $b := $n; my class C { multi method g(Int \\x) { $b := x }; multi method g(Str \\x) { $b';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { $b := x } }; my class E is C {}; my $q = 7; E.g($q); $b++; out "$b $q $n";
    is @out.join('~'), '8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { $b := x } }; my class E is C {}; my $q = 7; E.g(';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g(\x) { start { $b := x }.result } }; my $q = 7; C.g($q); $b++; out "$b $q $n";
    is @out.join('~'), '8 8 0', 'my $n = 0; my $b := $n; my class C { method g(\\x) { start { $b := x }.result } }; my $q = 7; C.g($q)';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { my $b = 3; method g(\x) { $b := x }; method h { $b } }; my $q = 7; C.g($q); $b++; out "$b $q $n {C.h}";
    is @out.join('~'), '1 7 1 7', 'my $n = 0; my $b := $n; my class C { my $b = 3; method g(\\x) { $b := x }; method h { $b } }; my $q =';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { method g($b is rw) { $b := 5 } }; my $q = 7; C.g($q); $b++; out "$b $q $n";
    is @out.join('~'), '1 7 1', 'my $n = 0; my $b := $n; my class C { method g($b is rw) { $b := 5 } }; my $q = 7; C.g($q); $b++; say';
}

{
    @out = ();
    my $b = 1; my class C { method g(\x) { $b := x } }; { my $b = 2; my $q = 7; C.g($q); out $b }; out $b;
    is @out.join('~'), '2~7', 'my $b = 1; my class C { method g(\\x) { $b := x } }; { my $b = 2; my $q = 7; C.g($q); say $b }; say $';
}

{
    @out = ();
    my $h = {a=>1}; my $b := $h<a>; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); $b++; out "$b $q $h";
    is @out.join('~'), '8 8 a	1', 'my $h = {a=>1}; my $b := $h<a>; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); $b++; s';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $f = { $b }; sub g(\x) { $b := x }; my $q = 7; g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; my $f = { $b }; sub g(\\x) { $b := x }; my $q = 7; g($q); say $f()';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $f = { $b }; my $g = -> \x { $b := x }; my $q = 7; $g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; my $f = { $b }; my $g = -> \\x { $b := x }; my $q = 7; $g($q); say $f()';
}

{
    @out = ();
    my $n = 0; my $b = 1; my $f = { $b }; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b = 1; my $f = { $b }; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q); s';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $f = { $b }; role RR { method g(\x) { $b := x } }; my $q = 7; RR.g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; my $f = { $b }; role RR { method g(\\x) { $b := x } }; my $q = 7; RR.g($q); s';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $f = { $b++ }; my class C { method g(\x) { $b := x } }; my $q = 7; C.g($q); $f(); out "$b $n $q";
    is @out.join('~'), '8 0 8', 'my $n = 0; my $b := $n; my $f = { $b++ }; my class C { method g(\\x) { $b := x } }; my $q = 7; C.g($q';
}

{
    @out = ();
    my $n = 0; my $b := $n; my class C { has $.a; method x { $!a = { $b := 5 } } }; C.new.x.(); out $b; out $n;
    is @out.join('~'), '5~0', 'my $n = 0; my $b := $n; my class C { has $.a; method x { $!a = { $b := 5 } } }; C.new.x.(); say $b; ';
}

{
    @out = ();
    my $b = 1; my $f = { $b }; sub g(\x) { $b := x }; my $q = 7; g($q); out $f();
    is @out.join('~'), '7', 'my $b = 1; my $f = { $b }; sub g(\\x) { $b := x }; my $q = 7; g($q); say $f()';
}

{
    @out = ();
    my $n = 0; my $b := $n; sub g(\x) { $b := x }; my $f = { $b }; my $q = 7; g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; sub g(\\x) { $b := x }; my $f = { $b }; my $q = 7; g($q); say $f()';
}

{
    @out = ();
    my $n = 0; my $b := $n; my $f = { $b }; my &g = -> \x { $b := x }; my $q = 7; g($q); out $f();
    is @out.join('~'), '7', 'my $n = 0; my $b := $n; my $f = { $b }; my &g = -> \\x { $b := x }; my $q = 7; g($q); say $f()';
}

{
    @out = ();
    my class C { method m { 1 } }; my $n = 0; my $b := $n; my class K { has $.a = do { $b := 5; 1 } }; K.new; out $b; out $n;
    is @out.join('~'), '5~0', 'my class C { method m { 1 } }; my $n = 0; my $b := $n; my class K { has $.a = do { $b := 5; 1 } }; K';
}
