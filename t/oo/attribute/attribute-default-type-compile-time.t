use Test;

plan 43;

# `has Int $.a = "x"`: a default that can never fit its attribute is refused
# when the program is compiled, before any of it runs.

sub refused(Str $code, Str $got, Str $expected) {
    my $*RAN = 0;
    try EVAL '$*RAN = 1; ' ~ $code;
    is $!.^name, 'X::TypeCheck::Attribute::Default', "$code is refused";
    is "$!.got() $!.expected() $*RAN", "$got $expected 0", "$code: the types, and nothing ran";
}

refused 'class A1 { has Int $.a = "x" }', 'Str', 'Int';
refused 'class A2 { has Int $!a = "x{1}" }', 'Str', 'Int';
refused 'class A3 { has Int $.a is rw = ("x") }', 'Str', 'Int';
refused 'class A4 { has Str $.a = 5 }', 'Int', 'Str';
refused 'role A5 { has Int $.a = "x" }', 'Str', 'Int';
refused 'class A6 { has Int $.a = Str }', 'Str', 'Int';
refused 'class A7 { has Int:D $.a = Int }', 'Int', 'Int:D';
refused 'class A8 { has Int:U $.a = 1 }', 'Int', 'Int:U';
refused 'class A9 { has Callable $.a = 1 }', 'Int', 'Callable';
refused 'class B1 { has Int $.a = Any }', 'Any', 'Int';
refused 'class H1 {}; class B2 { has H1 $.a = 1 }', 'Int', 'H1';
refused 'class H2 {}; class G2 {}; class B3 { has H2 $.a = G2 }', 'G2', 'H2';
refused 'class G3 {}; class B4 { has Int $.a = G3 }', 'G3', 'Int';
refused 'if 0 { my class B5 { has Int $.a = "x" } }', 'Str', 'Int';
refused 'class B6 { class H {}; has H $.a = "x" }', 'Str', 'B6::H';

throws-like 'class C1 { has Int $.a is default("x") }', X::TypeCheck::Attribute::Default,
    message => /'Can never assign default value Str ("x") to attribute \'$!a\', it expects: Int'/,
    'the argument of `is default` is reported as a value';

# What the text does not show to be wrong is left alone.
sub accepted(Str $code) {
    lives-ok { EVAL $code }, "$code compiles";
}
accepted 'class D1 { has int $.a = 1; has num32 $.b = 1e0 }; D1.new';
accepted 'class H4 {}; class G4 is H4 {}; class D2 { has H4 $.a = G4; has H4 $.b = H4 }; D2.new';
accepted 'subset P1 of Int where 1; class D3 { has P1 $.a = "x" }';
accepted 'class D4 { has Int $.a where 1 = "x" }';
accepted 'class D5 { has UInt $.a = "x" }';
accepted 'class D6 { has Str $.a = pi; has Str $.b = False; has Str $.c = 3i }';
accepted 'class D7 { has Int() $.a = "5"; has Cool $.b = "x"; has Numeric $.c = Int }; D7.new';
accepted 'class D8 { has Positional $.a = Array; has Stringy $.b = "x"; has Any $.c = Mu }';
accepted 'class D9 { has Int @.a = "x"; has Int $.b = Nil }';
accepted 'role R9[::T] { has T $.a = "x" }';
accepted 'class E1 { has Exception $.a = X::AdHoc; has Blob $.b = Buf }; E1.new';
accepted 'class E2 {...}; class E3 { has E2 $.a = E2 }; class E2 {}';

