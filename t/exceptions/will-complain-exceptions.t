use v6;
use experimental :will-complain;
use Test;

# `will complain BLOCK`: the block words the end of the message of a failed
# type check (#23262). Every message was measured on rakudo 2026.11.

plan 49;

sub message(&code) {
    try code();
    $! ?? $!.message !! 'lived';
}

subset Pos of Int will complain { "Pos wants {.raku}" } where * > 0;
class Cls will complain { "Cls wants {.raku}" } { }
enum Num2 will complain { "Num2 wants {.raku}" } <na nb>;
grammar Gram will complain { "Gram wants {.raku}" } { token TOP { a } }
module Mod will complain { "nobody asks" } { }

# --- on a variable
{
    my Int $x will complain { "int, not {.raku}" };
    is message({ $x = "a" }), 'Type check failed in assignment to $x; int, not "a"', 'a scalar';
    $x = 5;
    is $x, 5, 'a value that passes is stored';
    sub inner { $x = "q" }
    is message(&inner), 'Type check failed in assignment to $x; int, not "q"', 'from a closure over it';
    {
        my Int $x;
        is message({ $x = "a" }), 'Type check failed in assignment to $x; expected Int but got Str ("a")',
            'an inner variable of the name has none';
    }
    is message({ $x = "b" }), 'Type check failed in assignment to $x; int, not "b"',
        'the outer one keeps its own after the block';
}
is message({ my Int $i will complain { "init {.raku}" } = "a".item }),
    'Type check failed in assignment to $i; init "a"', 'the initializer is checked against it too';
{
    my Int @a will complain { "elem {.raku}" };
    is message({ @a[0] = "x" }), 'Type check failed for an element of @a; elem "x"', 'an array element';
    is message({ @a = 1, "x" }), 'Type check failed for an element of @a; elem "x"', 'an array assignment';
    my Int %h will complain { "val {.raku}" };
    is message({ %h<a> = "x" }), 'Type check failed for an element of %h; val "x"', 'a hash value';
}
{
    my $any will complain { "m" } = 1;
    is $any, 1, 'an untyped variable takes the trait';
}

# --- on a type
{
    my Pos $x;
    is message({ $x = -1 }), 'Type check failed in assignment to $x; Pos wants -1', 'a subset: assignment';
    is message({ $x = "s" }), 'Type check failed in assignment to $x; Pos wants "s"', 'a subset: the base type fails';
    is message({ my Pos $y := -1 }), 'Type check failed in binding; Pos wants -1', 'a subset: binding';
    sub f(Pos $p) { $p }
    my $minus = -1;
    is message({ f($minus) }), q[Constraint type check failed in binding to parameter '$p'; Pos wants -1], 'a subset: a parameter';
    is message({ (-> Pos $p { $p })($minus) }), q[Constraint type check failed in binding to parameter '$p'; Pos wants -1], 'a subset: a pointy block';
    sub r(--> Pos) { $minus }
    is message({ r() }), 'Type check failed for return value; Pos wants -1', 'a subset: a return value';
    my Pos @a;
    is message({ @a[0] = -1 }), 'Type check failed for an element of @a; Pos wants -1', 'a subset: an array element';
    is message({ @a = 1, -1 }), 'Type check failed for an element of @a; Pos wants -1', 'a subset: an array assignment';
    my Pos %h;
    is message({ %h<a> = -1 }), 'Type check failed for an element of %h; Pos wants -1', 'a subset: a hash value';
    class HasPos { has Pos $.a is rw }
    is message({ HasPos.new(a => -1) }), 'Type check failed in assignment to $!a; Pos wants -1', 'a subset: an attribute at construction';
    is message({ HasPos.new(a => 1).a = -1 }), 'Type check failed in assignment to $!a; Pos wants -1', 'a subset: an attribute assignment';
    subset Deeper of Pos where * > 5;
    is message({ my Deeper $d = $minus }), 'Type check failed in assignment to $d; expected Deeper but got Int (-1)',
        'a subset of the subset does not inherit it';
    is message({ my Pos:D $d = $minus }), 'Type check failed in assignment to $d; expected Pos:D but got Int (-1)',
        'the :D form does not have it';
    is -1 ~~ Pos, False, 'a smartmatch does not complain';
}
{
    my $one = 1;
    is message({ my Cls $c = $one }), 'Type check failed in assignment to $c; Cls wants 1', 'a class';
    is message({ my Num2 $c = $one }), 'Type check failed in assignment to $c; Num2 wants 1', 'an enum';
    is message({ my Gram $c = $one }), 'Type check failed in assignment to $c; Gram wants 1', 'a grammar';
    ok Mod.^name eq 'Mod', 'a module takes the trait';
}
{
    my $seen = 9;
    subset Closed of Int will complain { "saw $seen" } where * > 0;
    my Closed $x;
    is message({ $x = -1 }), 'Type check failed in assignment to $x; saw 9', 'the block closes over its scope';
    $seen = 10;
    is message({ $x = -1 }), 'Type check failed in assignment to $x; saw 10', '... and reads it when it runs';
    subset Pointy of Int will complain -> $v { "pointy $v" } where * > 0;
    is message({ my Pointy $p = -3 }), 'Type check failed in assignment to $p; pointy -3', 'a pointy block';
    subset NoStr of Int will complain { 42 } where * > 0;
    throws-like { my NoStr $p = -3 }, X::TypeCheck::Assignment, 'a block that gives no Str';
    subset Dies of Int will complain { die "boo" } where * > 0;
    throws-like { my Dies $p = -3 }, X::TypeCheck::Assignment, 'a block that dies';
}

# --- on an attribute
{
    class Att {
        has Int $.a is rw will complain { "attr {.raku}" };
        method set($v) { $!a = $v }
    }
    is message({ Att.new.a = "x" }), 'Type check failed in assignment to $!a; attr "x"', 'an attribute through its accessor';
    is message({ Att.new(a => "x") }), 'Type check failed in assignment to $!a; attr "x"', 'an attribute at construction';
    is message({ Att.new.set("x") }), 'Type check failed in assignment to $!a; attr "x"', 'an attribute in a method';
}

# --- on a parameter
{
    sub named(Int :$x will complain { "named {.raku}" }) { }
    is message({ named(x => "x") }), q[Type check failed in binding to parameter '$x'; named "x"], 'a named parameter';
    sub where-ed(Int $x will complain { "pos {.raku}" } where * > 3) { }
    is message({ where-ed(|(1,)) }), q[Constraint type check failed in binding to parameter '$x'; pos 1], 'with a where clause';
}

# --- on a declaration group
{
    my Int ($x, $y) will complain { "group {.raku}" };
    is message({ $x = "a" }), 'Type check failed in assignment to $x; group "a"', 'the first of a group';
    is message({ $y = "b" }), 'Type check failed in assignment to $y; group "b"', 'the second of a group';
    is message({ my Int ($p, $q) will complain { "init {.raku}" } = 1, "z" }),
        'Type check failed in assignment to $q; init "z"', 'a group with an initializer';
    my (Int $e will complain { "own {.raku}" }, $f);
    is message({ $e = "a" }), 'Type check failed in assignment to $e; own "a"', 'an element of a group';
    my (Int $g will complain { "own" }, Int $h) will complain { "both {.raku}" };
    is message({ $g = "a" }), 'Type check failed in assignment to $g; both "a"', 'the trait of the group wins';
    my (Int $i is default(3) will complain { "own {.raku}" }, Int $j);
    is message({ $i = "a" }), 'Type check failed in assignment to $i; own "a"', 'beside another trait';
    is $i, 3, '... which works too';
}

# --- a long text is wrapped
{
    my $long = "word " x 25;
    subset Long of Int will complain { "$long; tail" } where * > 0;
    my $m = message({ my Long $x = -1 });
    is $m.lines.elems, 2, 'a text over 72 columns takes two lines';
    is $m.words.join(" "), "Type check failed in assignment to \$x; {("word" xx 25).join(" ")} ; tail", '... with the same words';
}

# --- what refuses it
throws-like 'use experimental :will-complain; my role R will complain { "x" } { }', X::Comp,
    message => /"Cannot use 'will complain' on role 'R'."/, 'a role';
throws-like 'use experimental :will-complain; sub f() will complain { "x" } { }', X::Comp,
    message => /"Cannot use 'will complain' on a sub 'f'."/, 'a sub';
