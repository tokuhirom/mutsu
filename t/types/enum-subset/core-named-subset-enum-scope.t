use v6;
use Test;

# A `my enum` or `my subset` that takes a core type's name hides that type in
# its own scope only, and there every check goes by it (#24384, #24373).
plan 38;

{
    { my enum Str (:A<f>); }
    ok "a" ~~ Str, "a value matches Str after a block's enum Str";
    is ("a", 1).grep(Str).elems, 1, "... in grep, too";
    my $t = Str;
    ok "a" ~~ $t, "... and through a variable";
    ok "a" ~~ any(Str, Int), "... and in a junction";
}
{
    { my enum Int (:A<f>); }
    ok 1 ~~ Int, "a value matches Int after a block's enum Int";
}
{
    sub g { my enum Str (:A<f>); 1 }
    g;
    ok "a" ~~ Str, "a value matches Str after a routine's enum Str";
}
{
    { my enum Str (:A<f>); nok "a" ~~ Str, "inside the block, Str is the enum" }
    ok "a" ~~ Str, "... and after it the core type";
}
{
    EVAL 'my enum Str (:A<f>); 1';
    ok "a" ~~ Str, "an EVAL's enum Str ends with the EVAL";
    EVAL 'my subset Str of Any where 3; 1';
    ok "a" ~~ Str, "... and so does its subset Str";
    EVAL 'my enum Int (:A<f>); 1';
    ok 1 ~~ Int, "... and its enum Int";
}
{
    my enum Str <A B>;
    is Str.^name, "Str", "the enum has the name it was given";
    is A.raku, "Str::A", "... and so have its values";
    ok A ~~ Str, "... which match it";
    is Str(1), B, "... and it converts a number to a value";
}
{
    my subset Int of Any where { $_ ~~ Str };
    my Int $x = "a";
    $x = "b";
    is $x, "b", "a variable of a subset Int takes what the subset takes";
    try $x = 5;
    is $x, "b", "... and refuses a number";
    my $c = { try $x = 6; $x };
    is $c(), "b", "... also from a closure";
    my Int @a = "a";
    try @a.push(5);
    is @a.elems, 1, "an array of it refuses a number";
    my Int %h = a => "a";
    try %h<b> = 5;
    is %h.elems, 1, "... and so does a hash";
    sub f(Int $x) { $x }
    is f("a"), "a", "a parameter of it takes a string";
    dies-ok { my $five = 5; f($five) }, "... and refuses a number";
}
{
    my Int $k = 1;
    try $k = "x";
    is $k, 1, "a sibling block's Int is the core type";
    my Int @b = 1;
    try @b.push("x");
    is @b.elems, 1, "... in an array, too";
}
{
    sub f { my subset Int of Any where Str; my Int $x = "a"; $x = "b"; try $x = 3; $x }
    is f() ~ f(), "bb", "a routine's subset Int holds on every call";
}
{
    my int $k = 1;
    $k = 2;
    is $k, 2, "a native variable beside a block with a subset int";
    { my subset int of Any where { $_ ~~ Str }; my int $s = "q"; is $s, "q", "... which holds in its block" }
}
{
    class C {
        my subset Int of Any where Str;
        has Int $.a is rw;
        method m(Int $x) { $x }
    }
    my $c = C.new(a => "x");
    is $c.a, "x", "an attribute of a class's own subset Int takes what the subset takes";
    my $five = 5;
    try $c.a = $five;
    is $c.a, "x", "... and refuses a number";
    dies-ok { C.new(a => $five) }, "... also in .new";
    dies-ok { $c.m($five) }, "... as a parameter does";
}
{
    module M {
        my subset Int of Any where Str;
        our sub f(Int $x) { $x }
        our sub g { my Int $y = "a"; try $y = 5; $y }
    }
    is M::f("a") ~ M::g(), "aa", "a module's subset Int holds in its routines";
    my Int $z = 5;
    try $z = "x";
    is $z, 5, "... and not outside the module";
}
{
    sub h { my enum Num <P Q>; Num(1).raku }
    is h(), "Num::Q", "a call of the name converts to the routine's enum";
    is Num(1).raku, "1e0", "... and outside it to the core type";
    { my subset Str of Any where Int; is Str(1).raku, "1", "a call of a subset's name does not make a Str"; }
    { my class Str { method CALL-ME($x) { 42 } }; is Str(1), 42, "a call of a class's name reaches its CALL-ME"; }
}
{
    class Foo { }
    EVAL 'my subset Foo of Any where 3; 1';
    ok Foo.new ~~ Foo, "an EVAL's subset leaves a class of its name alone";
}
