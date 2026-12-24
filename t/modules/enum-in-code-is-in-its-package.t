use Test;

# An `our` enum, constant or package declared in code that has not run is in its
# package all the same (#23642).

plan 27;

sub never { enum E1 <A1 B1> }
is E1::A1.raku, 'E1::A1', 'the enum of a sub that never runs';
is E1::B1.value, 1, '... and its second value';
is E1.enums.elems, 2, '.enums';
is E1(1), 'B1', 'a coercion call';
is A1, 'A1', 'its key is in the package too';

my $count = 0;
sub counted { enum E2 (A2 => do { $count++; 5 }); A2.value }
is counted(), 5, 'a value from an expression';
counted();
ok $count <= 1, 'it is computed once';

if 0 { enum E3 (A3 => 7) }
is E3::A3.value, 7, 'the enum of a branch that is not taken';
{ enum E4 <A4> }
is E4::A4, 'A4', 'the enum of a block';

class Zed { }
{ enum E5 <Zed Other> }
is Zed.^name, 'Zed', 'a key does not replace a type of its name';
is E5::Zed.value, 0, '... which is in the enum';

class C1 { method m { enum E6 <A6>; A6 } }
is C1::E6::A6, 'A6', 'the enum of a method is in its class';
is C1.m, 'A6', '... and the method reads it';

if 0 {
    class C2 {
        our constant K = 3 + 4;
        constant @L = 1, 2;
        constant $q = 5;
        enum E7 <A7>;
    }
}
is C2::K, 7, 'a constant of a class in code that never runs';
is-deeply @C2::L, (1, 2), '... an array one';
is $C2::q, 5, '... a scalar one';
is C2::E7::A7, 'A7', '... and its enum';

if 0 {
    module M1 {
        enum E8 <A8>;
        our sub h { 5 }
        class D { method v { 6 } }
    }
}
is M1::E8::A8, 'A8', 'the enum of a module there';
is M1::h(), 5, '... its our sub';
is M1::D.v, 6, '... and its class';

module M2 { sub f { enum E9 <A9 B9>; (A9, B9) }; our sub g { f() } }
is M2::E9::B9, 'B9', 'the enum of a routine of a module';
is-deeply M2::g(), (M2::E9::A9, M2::E9::B9), 'the values are the same ones';
is-deeply M2::g(), M2::g(), '... on every call';

{
    constant V10 = 7;
    enum E10 (A10 => V10);
    is A10.value, 7, 'a value read from a constant of the block';
}
sub with-param($n) { enum E11 <A11>; E11::A11 === A11 && $n }
ok with-param(1), 'the enum of a sub with a parameter';
class C3 { method m { enum E12 <A12 Shared>; Shared === E12::Shared && Shared === C3::E12::Shared } }
enum Later (:Shared(4));
ok C3.m, 'the key a method reads is the one of its class';
is Shared.value, 4, '... and not the one of an enum after it';
