use Test;

# A type declared in a package's body has its short name in that body only
# (https://github.com/tokuhirom/mutsu/issues/24174).

plan 31;

sub refused(Str $code, Str $name, Str $what) {
    throws-like { EVAL $code }, X::Undeclared::Symbols, $what,
        message => /'Undeclared routine:' \s+ $name \s 'used at line'/;
}

refused 'module M1 { class O1 { } }; O1', 'O1', 'a class of a module';
refused 'module M2 { our class O2 { } }; M2::O2; O2', 'O2', 'an our class of a module';
refused 'module M3 { my class O3 { } }; O3', 'O3', 'a my class of a module';
refused 'module M4 { role O4 { } }; O4', 'O4', 'a role of a module';
refused 'module M5 { enum O5 <a5 b5> }; O5', 'O5', 'an enum of a module';
refused 'module M6 { subset O6 of Int }; O6', 'O6', 'a subset of a module';
refused 'module M7 { module O7 { } }; O7', 'O7', 'a module of a module';
refused 'package M8 { class O8 { } }; O8', 'O8', 'a class of a package';
refused 'class M9 { class O9 { } }; O9', 'O9', 'a class of a class';
refused 'module M10 { class O10 { } }; sub f { O10 }; 1', 'O10', 'in a sub that is not called';
refused 'module M11 { class O11 { } }; 3 ~~ O11', 'O11', 'on the right of a smartmatch';
refused 'module M12 { module K12 { class O12 { } }; O12 }', 'O12', 'a nested package\'s, in the outer one';
refused 'package M13 { class O13 { } }; package N13 { O13 }', 'O13', 'in another package';
refused 'module M14 { class A14::B14 { } }; A14', 'A14', 'the package a qualified name declares';
refused 'module M15 { class N15 is export { }; class O15 { } }; import M15; O15', 'O15',
    'a class that is not exported, after an import';
refused 'module M16 { class O16 is export { } }; O16', 'O16', 'an exported class without an import';

is-deeply EVAL('module N1 { class P1 is export { } }; import N1; P1.^name'), 'N1::P1', 'an imported class';
is-deeply EVAL('module N12 { my class P2 is export { } }; import N12; P2.^name'), 'N12::P2', 'an imported my class';
is-deeply EVAL('module N13 { role P3 is export { } }; import N13; P3.^name'), 'N13::P3', 'an imported role';
is-deeply EVAL('module N14 { subset P4 of Int is export }; import N14; P4.^name'), 'N14::P4', 'an imported subset';
is-deeply EVAL('module N15 { enum P5 is export <a5> }; import N15; P5.enums.keys.List'), ('a5',), 'an imported enum';
is EVAL('module N2 { class P2 { }; our sub f { P2.^name } }; N2::f()'), 'N2::P2', 'in a sub of the body';
is EVAL('module N3 { class P3 { }; class Q3 { method m { P3.^name } } }; N3::Q3.m'), 'N3::P3',
    'in a class nested in the body';
is EVAL('module N4 { { class P4 { } }; our $r = P4.^name }; $N4::r'), 'N4::P4', 'declared in a block of the body';
is EVAL('module N5 { class P5 { } }; class P5 { }; P5.^name'), 'P5', 'the unit has one of that name too';
is EVAL('class P6 { }; module N6 { class P6 { }; our $r = P6.^name }; $N6::r ~ P6.^name'), 'N6::P6P6',
    'each name means its own';
is EVAL('module N7 { class P7 { } }; constant P7 = 5; P7'), 5, 'a constant of that name';
is EVAL('module N8 { class Rat { } }; Rat.^name'), 'Rat', 'a core type of that name';
is EVAL('module N9 { class P9 { } }; my %h = P9 => 3; %h<P9>'), 3, 'a pair key is no use of the type';
is EVAL('role R10[::T10] { method m { T10.^name } }; module N10 { class T10 { } }; R10[Int].new.m'), 'Int',
    'a type parameter of that name';
is EVAL('use MONKEY; class N11 { class P11 { } }; augment class N11 { method z { P11.^name } }; N11.z'),
    'N11::P11', 'in an augment of the package';
