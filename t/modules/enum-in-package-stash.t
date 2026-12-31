use Test;
use MONKEY-SEE-NO-EVAL;

# The stash of a package lists its enums and their keys, read from a routine too
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 33;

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
    is $got, $expected, $code.trim;
}

shows Q«package P0 { our $a = 1; our sub f {}; class C { }; enum E <x y>; subset S of Int }; sub f { P0::.keys.sort }; say f»,
    "(\$a \&f C E S x y)\n";
shows Q«package P1 { our $a = 1; our sub f {}; class C { }; enum E <x y>; subset S of Int }; say P1::.keys.sort»,
    "(\$a \&f C E S x y)\n";
shows Q«module M2 { enum E <x y>; our sub k { M2::.keys.sort } }; say M2::k»,
    "(\&k E x y)\n";
shows Q«module M3 { our enum E (a => 1, b => 2); my enum F <c d> }; class Z3 { method k { M3::.keys.sort } }; say Z3.k; say M3::.keys.sort»,
    "(E a b)\n(E a b)\n";
shows Q«package P4 { enum E <x y> }; sub f { P4::<E>.raku, P4::<x>.raku, P4::E::.keys.sort }; say f»,
    "(E E::x (x y))\n";
shows Q«package P5 { enum E <x y> }; sub f { P5::<x>:exists, P5::<E>:exists, P5::<q>:exists }; say f»,
    "(True True False)\n";
shows Q«package P6 { package Q6 { enum E <x y> } }; sub f { P6::.keys, P6::Q6::.keys.sort }; say f»,
    "((Q6) (E x y))\n";
shows Q«class A7 { enum E <x y>; method k { A7::.keys.sort } }; say A7.k; say A7::.keys.sort»,
    "(E x y)\n(E x y)\n";
shows Q«class A8 { my enum E <x y>; method k { A8::.keys.sort } }; say A8.k»,
    "()\n";
shows Q«role R9 { enum E <x y> }; sub f { R9::.keys.sort }; say f»,
    "ERR Cannot declare our-scoped enum inside of a role";
shows Q«package P10 { enum E <x y>; our $x1 = 3 }; sub f { P10::.values.map(*.raku).sort }; say f»,
    "(3 E E::x E::y)\n";
shows Q«package P11 { enum E <x y> }; my &c = { P11::.pairs.map(*.key).sort }; say c()»,
    "(E x y)\n";
shows Q«package P12 { enum <x y> }; sub f { P12::.keys.sort }; say f»,
    "(x y)\n";
shows Q«package P13 { constant E = 3; enum F (E2 => "a") }; sub f { P13::.keys.sort }; say f»,
    "(E E2 F)\n";
shows Q«package P14 { my enum <x y>; our $q }; sub f { P14::.keys.sort }; say f»,
    "(\$q)\n";
shows Q«package P15 { enum E () }; sub f { P15::.keys.sort }; say f»,
    "(E)\n";
shows Q«package P17 { our sub g { enum E <x y>; 1 } }; sub f { P17::.keys.sort }; say f; P17::g(); say f»,
    "(\&g E x y)\n(\&g E x y)\n";
shows Q«package P18 { enum E <x y>; class x {} }; sub f { P18::.keys.sort, P18::<x>.raku }; say f»,
    "ERR Redeclaration of symbol 'x'.";
shows Q«package P19 { enum E <x y> }; sub f { P19::<E>:delete; P19::.keys.sort }; say f»,
    "(x y)\n";
shows Q«package P20 { enum E <x y> }; sub f { P20::{'x'}.value, ::('P20::E').raku, ::('P20::y').raku }; say f»,
    "(0 E E::y)\n";
shows Q«package P21 { enum E <x y> }; sub f { P21.WHO.keys.sort, P21.WHO<E>.raku }; say f»,
    "((E x y) E)\n";
shows Q«package P22 { enum E <x y> }; sub f { P22::.elems }; say f»,
    "3\n";
shows Q«package P23 { enum Q23::E <x y> }; sub f { P23::.keys.sort, P23::Q23::.keys.sort }; say f»,
    "((Q23 x y) (E))\n";
shows Q«class A24 { enum E <x y> }; class B24 is A24 { }; sub f { B24::.keys.sort }; say f»,
    "()\n";
shows Q«package P25 { enum E <x y>; sub E { 3 } }; sub f { P25::.keys.sort }; say f»,
    "(E x y)\n";
shows Q«package P26 { enum <x y>; our sub k { x.raku, P26::x.raku } }; say P26::k; say P26::<x>.raku»,
    "(::x ::x)\n::x\n";
shows Q«package P27 { my $e = enum <x y>; our sub k { P27::.keys.sort } }; say P27::k»,
    "(\&k x y)\n";
shows Q«package P28 { BEGIN { my $k = 1 }; enum E «:a(1) :b(2)» }; sub f { P28::.pairs.sort.raku }; say f»,
    "(:E(E), :a(E::a), :b(E::b)).Seq\n";
shows Q«sub f { package P29 { enum E <x y> }; P29::.keys.sort }; say f; say P29::.keys.sort»,
    "(E x y)\n(E x y)\n";
shows Q«package P30 { enum E <x y> }; say (start { P30::.keys.sort }).result»,
    "(E x y)\n";
shows Q«package P31 { enum E <x y> }; say EVAL 'sub f { P31::.keys.sort }; f'»,
    "(E x y)\n";
shows Q«package P32 { }; EVAL 'package P32 { enum E <x y> }'; sub f { P32::.keys.sort }; say f»,
    "(E x y)\n";
shows Q«package P33 { enum E <x y> }; for P33::.kv -> $k, $v { say $k, $v.raku if $k eq "E" }»,
    "EE\n";
