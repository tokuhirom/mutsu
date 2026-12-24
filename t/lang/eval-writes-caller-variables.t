use Test;

# Code in an EVAL that writes a variable of the code around the EVAL.

plan 40;

# Routines the EVAL declares
{ my $s = 1; EVAL 'my class P { method m { $s = 5 } }; P.m'; is $s, 5, 'a method' }
{ my $s = 1; EVAL 'my class P { method m { $s = 5 } }; P.m; is $s, 5, "a method, seen in the EVAL"' }
{ my $s = 1; EVAL 'my class P { method m { $s++ } }; P.m; P.m'; is $s, 3, 'a method that increments' }
{ my $s = 1; my \p = EVAL 'my class P { method m { $s = 5 } }; P'; p.m; is $s, 5, 'a method called after the EVAL' }
{ my $s = 1; my \p = EVAL 'my class P { method m { $s = 5 } }; P'; $s = 7; p.m; is $s, 5, 'after another write' }
{ my $s = 1; my \p = EVAL 'my class P { method m { $s } }; P'; $s = 7; is p.m, 7, 'a method that reads it later' }
{ my $s = 1; my \p = EVAL 'my class P { method m { my &f = { $s = 5 }; f() } }; P'; p.m; is $s, 5, 'a closure in a method' }
{ my $s = 1; EVAL 'my class P { multi method m(Int) { $s = 5 } }; P.m(3)'; is $s, 5, 'a multi method' }
{ my $s = 1; EVAL 'my class P { submethod BUILD { $s++ } }; P.new; P.new'; is $s, 3, 'BUILD' }
{ my $s = 1; EVAL 'my class P { has $.x = ($s = 5) }; P.new'; is $s, 5, 'the default of an attribute' }
{ my $s = 1; EVAL 'my class P { sub f { $s = 5 }; f }'; is $s, 5, 'a sub in a class' }
{ my $s = 1; EVAL 'my $x = class { method m { $s = 5 } }; $x.m'; is $s, 5, 'a method of a class without a name' }
{ my $s = 1; EVAL 'my class P { my $z = 1; method m { $z++; $s = $z } }; P.m; P.m'; is $s, 3, 'from a variable of the class' }
{ my $s = 1; EVAL 'multi sub f(Int) { $s = 5 }; f(3)'; is $s, 5, 'a multi' }
{ my $s = 1; EVAL 'sub f { $s = 5 }; f'; is $s, 5, 'a sub' }
{ my $s = 1; EVAL '{ my class P { method m { $s = 5 } }; P.m }'; is $s, 5, 'a method of a class in a block' }
{ my $s = 1; EVAL 'use MONKEY-TYPING; augment class Int { method set-it-from-eval { $s = 5 } }; 3.set-it-from-eval'; is $s, 5, 'an augmented method' }
{ my $s = 1; EVAL 'my grammar G { token TOP { a { $s = 5 } } }; G.parse("a")'; is $s, 5, 'a block in a token' }
{ my $s = 1; EVAL 'my role P { method m { $s = 5 } }; my class Q does P {}; Q.m'; is $s, 5, 'a method of a role' }
{ my $s = 1; EVAL 'my role P { $s = 5 }; my class Q does P {}'; is $s, 5, 'the body of a role' }
{ my $s = 1; EVAL 'my role P { BEGIN $s = 5 }'; is $s, 5, 'BEGIN in a role' }
{ my $s; EVAL 'my role P { sub foo { 5 }; BEGIN $s = foo() }'; is $s, 5, 'BEGIN with a sub of the role' }
sub outer { my $s = 1; EVAL 'my class P { method m { $s = 5 } }; P.m'; $s }
is outer(), 5, 'in a sub';
is outer(), 5, 'and again';
{ my $s = 1; my &f = { EVAL 'my class P { method m { $s++ } }; P.m' }; f(); f(); is $s, 3, 'in a closure' }
{ my $s = 1; EVAL 'my $s = 2; my class P { method m { $s = 5 } }; P.m'; is $s, 1, "the EVAL's own variable is another" }

# A unit package in the EVAL
{ my $s = 1; EVAL 'unit package EvalW1; $s = 5'; is $s, 5, 'after unit package' }
{ my $s = 1; EVAL 'unit module EvalW2; my $z = 4; $s = $z'; is $s, 4, 'after unit module' }
{ my @s = 1; EVAL 'unit package EvalW3; @s = 5, 6'; is-deeply @s, [5, 6], 'an array' }
{ my %s; EVAL 'unit package EvalW4; %s = a => 1'; is-deeply %s, %(a => 1), 'a hash' }
{ EVAL 'unit package EvalW5; our $s = 4; $s = 5'; is $::('EvalW5::s'), 5, 'an `our` of the package stays one' }

# An EVAL in a package
module EvalQ {
    my $s = 1;
    EVAL '$s = 5';
    is $s, 5, 'a lexical of the module around the EVAL';
    ok !(EvalQ::<$s>:exists), 'no package variable is made of it';
    my @a;
    EVAL '@a = 1, 2';
    is-deeply @a, [1, 2], 'its array';
    my %h;
    EVAL '%h = a => 1';
    is-deeply %h, %(a => 1), 'its hash';
    our $o = 1;
    EVAL '$o = 5';
    is $o, 5, 'an `our` variable of the module';
    is $EvalQ::o, 5, 'by its full name';
}
class EvalC {
    my $s = 1;
    EVAL '$s = 5';
    is $s, 5, 'a lexical of the class around the EVAL';
    method m { EVAL '$s = 6'; $s }
    method n { $s }
}
is EvalC.m, 6, 'in a method';
is EvalC.n, 6, 'and seen by another';
