use Test;
use MONKEY-SEE-NO-EVAL;

# A block has a `my` type named like a core type: the name means the core type outside of the block.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 26;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim.substr(1, *-1);
}

shows Q:to/CODE/, "2\n4\n";
    {my Int @I = 1, 2; sub f(Int @x) { @x.elems }; say f(@I); { my class Int { has $.v = 1 }; my Int @a = Int.new(v => 4),; sub g(Int @x) { @x[0].v }; say g(@a) }}
    CODE

shows Q:to/CODE/, "2\n";
    {sub f(Int @x) { @x.elems }; my Int @I = 1, 2; { my class Int { } }; say f(@I)}
    CODE

shows Q:to/CODE/, "1\n";
    {sub f(Int %h) { %h.elems }; my Int %h = a => 1; { my class Int { } }; say f(%h)}
    CODE

shows Q:to/CODE/, "2\n";
    {my Str @s = <a b>; sub f(Str @x) { @x.elems }; { my class Str { } }; say f(@s)}
    CODE

shows Q:to/CODE/, "Array[Int]\nArray[Int]\nTrue\nFalse\nTrue\n";
    {my Int @I = 1, 2; say @I.^name; { my class Int { }; my Int @a; say @a.^name; say @a ~~ Positional[Int]; say @I ~~ Positional[Int] }; say @I ~~ Positional[Int]}
    CODE

shows Q:to/CODE/, "7\n";
    {sub f(Int @x --> Int) { @x[0] }; { my class Int { } }; my Int @I = 7; say f(@I)}
    CODE

shows Q:to/CODE/, "Array[Int]\nok\n";
    {my Int @I = 1; sub f { my class Int { }; my Int @a; say @a.^name }; f; sub g(Int @x) { "ok" }; say g(@I)}
    CODE

shows Q:to/CODE/, "ok\n";
    {my Int @I = 1; { my role Int { } }; sub g(Int @x) { "ok" }; say g(@I)}
    CODE

shows Q:to/CODE/, "ok\n";
    {my Int @I = 1; { my subset Int of Str; }; sub g(Int @x) { "ok" }; say g(@I)}
    CODE

shows Q:to/CODE/, "ok\n";
    {my Int @I = 1; { my enum Int <a b>; }; sub g(Int @x) { "ok" }; say g(@I)}
    CODE

shows Q:to/CODE/, "2\n";
    {my Int @I = 1, 2; sub f(Cool @x) { @x.elems }; { my class Int { } }; say f(@I)}
    CODE

shows Q:to/CODE/, "5\nTrueTrue\nTrueTrueTrue\n";
    {{ my class Int { }; my Int @a; sub f(@x) { 5 }; say f(@a); say @a ~~ Positional[Int], @a ~~ Array[Int] }; my Int @b; say @b ~~ Array[Int], @b ~~ Positional[Int], @b ~~ Positional[Cool]}
    CODE

shows Q:to/CODE/, "1\n";
    {sub f(Int:D @x) { @x.elems }; { my class Int { } }; my Int @i = 1; say f(@i)}
    CODE

shows Q:to/CODE/, "TrueIntFalse\nTrue\n";
    {my Int @I = 1, 2; { my class Int { }; say @I ~~ Array, @I.of.^name, @I.of === Int }; say @I.of === Int}
    CODE

shows Q:to/CODE/, "[1 2]\n[4]\n7\n";
    {my Int @I = 1, 2; { my class Int { } }; my Int @J := @I; say @J; my @K := Array[Int].new(4); say @K; sub f(Int @x) { 7 }; say f(@K)}
    CODE

shows Q:to/CODE/, "5\nInt\n";
    {my %h{Int} = 1 => 2; sub f(%x) { 5 }; { my class Int { } }; say f(%h); say %h.keyof.^name}
    CODE

shows Q:to/CODE/, "is\n";
    {multi f(Int @x) { "i" }; multi f(Str @x) { "s" }; { my class Int { }; my class Str { } }; my Int @i; my Str @s; say f(@i), f(@s)}
    CODE

shows Q:to/CODE/, "Nil\nX::TypeCheck::Assignment\n";
    {my Int @I = 1, 2; { my class Int { }; sub f($x) { my Int @y; @y = @$x; 5 }; say try f(@I); say $!.^name }}
    CODE

shows Q:to/CODE/, "Nil\nX::TypeCheck::Binding::Parameter\nNil\nX::TypeCheck::Binding::Parameter\n";
    {my Int $i = 1; { my class Int { }; sub f(Int $x) { 5 }; my $c = $i; say try f($c); say $!.^name; $c = $i.WHAT; say try f($c); say $!.^name }}
    CODE

shows Q:to/CODE/, "(Positional[Int])\n(Int)\n";
    {class A { has Int @.x }; { my class Int { } }; say A.^attributes[0].type; say A.new(x => [1]).x.of}
    CODE

shows Q:to/CODE/, "Array[Array[Int]].new(Array[Int].new(1))(Array[Int])\n";
    {my Array[Int] @I = Array[Int].new(1),; { my class Int { } }; say @I.raku, @I.of}
    CODE

shows Q:to/CODE/, "X::TypeCheck::Return\nX::TypeCheck::Return\n";
    {{ my class Int { }; sub f($x --> Int) { $x }; try f(1); say $!.^name; try f(1.WHAT); say $!.^name }}
    CODE

shows Q:to/CODE/, "FalseFalseTrueTrueFalse\n";
    {my $i = 1; { my class Int { }; say $i ~~ Int, $i.WHAT ~~ Int, Int.new ~~ Int, Int ~~ Int, $i.WHAT === Int }}
    CODE

shows Q:to/CODE/, "Nil\n5\n5\n";
    {{ my class Int { }; sub f(Int $x) { 5 }; say try f(1.WHAT); say f(Int); say f(Int.new) }}
    CODE

shows Q:to/CODE/, "anyanyminemine\n";
    {{ my class Int { }; multi f(Int $x) { "mine" }; multi f($x) { "any" }; say f(1), f(1.WHAT), f(Int), f(Int.new) }}
    CODE

shows Q:to/CODE/, "TrueTrueTrue\nP\n";
    {{ my class Int { } }; subset P of Int; say P ~~ Int, P ~~ Cool, 3 ~~ P; say P.^name}
    CODE
