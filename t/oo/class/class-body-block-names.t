use Test;
use lib 't/lib';

# A method in a block of a class body reads the names of that block, and the
# rest of the class the names around it.

plan 28;

sub pk { 62 }
constant K = 11;
my &n = { 72 };

{
    sub w { my class C { sub pk { 40 }; { sub pk { 18 }; method m { pk } } }; (C.m, pk()).join(' ') }
    is w(), '18 62', 'a sub of the block over one of the class';
    sub v { my class C { sub pk { 40 }; { use BlockImportOverOuter; method m { pk } } }; (C.m, pk()).join(' ') }
    is v(), '506 62', 'an import of the block';
}
{
    my class C { my &n = { 52 }; { my &n = { 30 }; method m { n() } }; method q { n() } }
    is C.m, 30, 'a code variable of the block';
    is C.q, 52, 'the one of the class';
    my grammar G { my &n = { 52 }; if 1 { my &n = { 30 }; method m { n() } } }
    is G.m, 30, 'of an if';
}
{
    my class C { my $n = 13; if 1 { $n := 96; { my $n = 73 } }; method q { $n } }
    is C.q, 96, 'a bind in a block of the variable of the class';
    my class D { my @n = 13; for 1 { @n := [17]; { my @n = 8 } }; method q { @n } }
    is-deeply D.q, [17], 'of an array, in a for';
}
{
    sub w { my role R { do { sub pk { 14 }; method m { pk() } }; method q { pk() } }; (R.m, R.q, pk()).join(' ') }
    is w(), '14 62 62', 'a role of a sub';
    is w(), '14 62 62', 'the second call of the sub';
    for 1, 2 {
        my role R { if 1 { sub pk { 14 }; method m { pk() } } }
        is (R.new.m, pk()).join(' '), '14 62', "a role in a loop, pass $_";
    }
}
{
    my class C { given 1 { use BlockImportOverOuter; method m { pk() } }; method q { pk() } }
    is C.m, 506, 'an import of a given';
    is C.q, 62, 'not for the other methods';
    is pk(), 62, 'nor for the program';
    my class D { with 1 { use BlockImportOverOuter; method m { K }; method c { { K }() } }; method q { K } }
    is D.m, 505, 'an imported constant';
    is D.c, 505, 'in a closure of the method';
    is D.q, 11, 'the constant around';
}
class OC { { use BlockImportOverOuter; our sub h { K } }; our sub g { K } }
is OC::h(), 505, 'an our sub reads the constant its block imports';
is OC::g(), 11, 'another one the constant around the class';
package OP { { my \K = 3 + 4; our sub h { K } } }
is OP::h(), 7, 'a term of the block of a package';

throws-like 'class C { { my &no-such = { 40 }; method m { no-such() } }; method q { no-such() } }',
    X::Undeclared::Symbols, 'a code variable of the block is not known to the class';
throws-like 'class C { { sub no-such { 40 }; method m { no-such() } }; method q { no-such() } }',
    X::Undeclared::Symbols, 'nor is a sub';
throws-like 'class C { { sub no-such { 40 }; method m { no-such() } }; no-such() }',
    X::Undeclared::Symbols, 'nor to the statements of its body';
throws-like 'role R { { sub no-such { 40 }; method m { no-such() } }; method q { no-such() } }',
    X::Undeclared::Symbols, 'nor to a role';

# An attribute default that a closure of the method assigns.
{
    my class B {
        has $!r = False; has $!d = False;
        method cl { $!d = True; $!r = True; -> { $!r = $!d = False; Nil } }
        method s { "$!r $!d" }
    }
    my $b = B.new;
    my &c = $b.cl;
    is $b.s, 'True True', 'before the closure ran';
    c();
    is $b.s, 'False False', 'a closure assigns two attributes at once';
    my class E { has $!d = 1; method m { $!d = 2; my &g = { my $x = ($!d = 3); $x }; g() ~ $!d } }
    is E.new.m, '33', 'the value of an assignment to an attribute';
}
is n(), 72, 'the variable of the program';
