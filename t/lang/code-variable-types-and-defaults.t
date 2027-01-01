use Test;

# The type and the default of a & variable, also one declared in a list, and
# when another name of it stores Nil (#26004).

plan 37;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my ($c of Int); out $c.raku; try { $c = "a" }; out $!.^name;
    is @out.join('~'), 'Int~X::TypeCheck::Assignment', 'my ($c of Int); say $c.raku; try { $c = "a" }; say $!.^name';
}

{
    @out = ();
    my (Int &c); out &c.raku;
    is @out.join('~'), 'Callable[Int]', 'my (Int &c); say &c.raku';
}

{
    @out = ();
    my ($c of Int, $d) = 3, 4; out $c, $d;
    is @out.join('~'), '34', 'my ($c of Int, $d) = 3, 4; say $c, $d';
}

{
    @out = ();
    my (@c of Int, $d); out @c.raku;
    is @out.join('~'), 'Array[Int].new()', 'my (@c of Int, $d); say @c.raku';
}

{
    @out = ();
    my ($c of Int is rw, $d); out $c.raku;
    is @out.join('~'), 'Int', 'my ($c of Int is rw, $d); say $c.raku';
}

{
    @out = ();
    my (%c of Int); out %c.raku;
    is @out.join('~'), '(my Int %)', 'my (%c of Int); say %c.raku';
}

{
    @out = ();
    my (Int $x, Int &d) = 3, sub (--> Int) { 4 }; out d();
    is @out.join('~'), '4', 'my (Int $x, Int &d) = 3, sub (--> Int) { 4 }; say d()';
}

{
    @out = ();
    my ($c of Int is default(3)); out $c;
    is @out.join('~'), '3', 'my ($c of Int is default(3)); say $c';
}

{
    @out = ();
    my Int (&c, $x); out &c.raku, $x.raku;
    is @out.join('~'), 'Callable[Int]Int', 'my Int (&c, $x); say &c.raku, $x.raku';
}

{
    @out = ();
    my (Int &c) := (sub (--> Int) { 4 },); out c();
    is @out.join('~'), '4', 'my (Int &c) := (sub (--> Int) { 4 },); say c()';
}

{
    @out = ();
    my (&c of Int) = sub (--> Int) { 4 }; out c();
    is @out.join('~'), '4', 'my (&c of Int) = sub (--> Int) { 4 }; say c()';
}

{
    @out = ();
    our (Int &d); out &d.raku;
    is @out.join('~'), 'Callable[Int]', 'our (Int &d); say &d.raku';
}

{
    @out = ();
    state (Int &d); out &d.raku;
    is @out.join('~'), 'Callable[Int]', 'state (Int &d); say &d.raku';
}

{
    @out = ();
    out Q[my (Int &c);].AST.DEPARSE;
    is @out.join('~'), 'my (Int &c)
', 'say Q[my (Int &c);].AST.DEPARSE';
}

{
    @out = ();
    my $c is default(3) = 1; sub g { $c }; sub f(\x) { x = Nil }; f($c); out $c;
    is @out.join('~'), '3', 'my $c is default(3) = 1; sub g { $c }; sub f(\\x) { x = Nil }; f($c); say $c';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub f(\x) { x = Nil }; f(&c); out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; sub f(\\x) { x = Nil }; f(&c); say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub g { c() }; &c = Nil; out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; sub g { c() }; &c = Nil; say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub g { &c = Nil }; g; out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; sub g { &c = Nil }; g; say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; my $g = { c() }; sub f(\x) { x = Nil }; f(&c); out c(), $g();
    is @out.join('~'), '33', 'my &c is default({ 3 }) = { 1 }; my $g = { c() }; sub f(\\x) { x = Nil }; f(&c); say c(), $g()';
}

{
    @out = ();
    my &c is default({ 3 }); sub g { c() }; out c(), g();
    is @out.join('~'), '33', 'my &c is default({ 3 }); sub g { c() }; say c(), g()';
}

{
    @out = ();
    my &c is default({ 3 }); &c = { 4 }; sub g { c() }; out c(), g();
    is @out.join('~'), '44', 'my &c is default({ 3 }); &c = { 4 }; sub g { c() }; say c(), g()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; my $r := &c; $r = Nil; out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; my $r := &c; $r = Nil; say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; out c(), g();
    is @out.join('~'), '33', 'my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; say c(), g()';
}

{
    @out = ();
    my Int &c is default(sub (--> Int) { 3 }); sub g { c() }; out g();
    is @out.join('~'), '3', 'my Int &c is default(sub (--> Int) { 3 }); sub g { c() }; say g()';
}

{
    @out = ();
    my Int &c is default(sub (--> Int) { 3 }) = sub (--> Int) { 5 }; out c(); &c = Nil; out c();
    is @out.join('~'), '5~3', 'my Int &c is default(sub (--> Int) { 3 }) = sub (--> Int) { 5 }; say c(); &c = Nil; say c()';
}

{
    @out = ();
    my Int $c is default(3); out $c;
    is @out.join('~'), '3', 'my Int $c is default(3); say $c';
}

{
    @out = ();
    our &c is default({ 3 }); out c();
    is @out.join('~'), '3', 'our &c is default({ 3 }); say c()';
}

{
    @out = ();
    state &c is default({ 3 }); out c();
    is @out.join('~'), '3', 'state &c is default({ 3 }); say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub g { c() }; sub f(\x) { x = Nil }; f(&c); out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; sub g { c() }; sub f(\\x) { x = Nil }; f(&c); say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; say c()';
}

{
    @out = ();
    my &c is default({ 3 }) = { 1 }; sub g { &c }; my $r := &c; $r = Nil; out c();
    is @out.join('~'), '3', 'my &c is default({ 3 }) = { 1 }; sub g { &c }; my $r := &c; $r = Nil; say c()';
}

{
    @out = ();
    my $c is default(3) = 1; sub g { $c }; my $r := $c; $r = Nil; out $c, g();
    is @out.join('~'), '33', 'my $c is default(3) = 1; sub g { $c }; my $r := $c; $r = Nil; say $c, g()';
}

{
    @out = ();
    { my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; out c() };
    is @out.join('~'), '3', '{ my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; say c() }';
}

{
    @out = ();
    sub o { my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; out c() }; o; o;
    is @out.join('~'), '3~3', 'sub o { my &c is default({ 3 }) = { 1 }; sub g { c() }; my $r := &c; $r = Nil; say c() }; o; o';
}

{
    @out = ();
    sub o { my &c = { 1 }; sub g { c() }; my $r := &c; try { $r = 5 }; out $!.^name, c() }; o; o;
    is @out.join('~'), 'X::TypeCheck::Assignment1~X::TypeCheck::Assignment1', 'sub o { my &c = { 1 }; sub g { c() }; my $r := &c; try { $r = 5 }; say $!.^name, c() }; o; o';
}

{
    @out = ();
    my &c = { 1 }; sub g { c() }; my $r := &c; try { $r = 5 }; out $!.^name, c(), g();
    is @out.join('~'), 'X::TypeCheck::Assignment11', 'my &c = { 1 }; sub g { c() }; my $r := &c; try { $r = 5 }; say $!.^name, c(), g()';
}

{
    @out = ();
    my $x = { 1 }; my &c := $x; sub g { c() }; $x = { 5 }; out g(); $x = 5; out $x;
    is @out.join('~'), '5~5', 'my $x = { 1 }; my &c := $x; sub g { c() }; $x = { 5 }; say g(); $x = 5; say $x';
}
