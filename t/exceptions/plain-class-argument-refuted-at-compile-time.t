use v6;
use Test;

# A call that hands a class of the program to a parameter of another kind can
# never work, and Rakudo says so when it compiles the call.

plan 13;

sub refused(Str $code, Str $what) {
    my $ran = False;
    my $*RAN = sub { $ran = True };
    try EVAL '$*RAN(); ' ~ $code;
    ok ($! ~~ X::TypeCheck::Argument and not $ran), $what;
}
sub taken(Str $code, Str $what) { lives-ok { EVAL $code }, $what }

refused 'my class C { }; sub g(Int $x) { }; g(C)', 'the class itself';
refused 'my class C { }; sub g(Int $x) { }; sub f(C $s) { g($s) }', 'a parameter typed by it';
refused 'my class C { }; sub g(Int $x) { }; my C $s; g($s)', 'a variable typed by it';
refused 'my class C { }; sub g(@x) { }; g(C)', 'an array parameter';
refused 'my class C { }; sub g(C $x, Int $y) { }; g(C, C)', 'behind a parameter that takes it';
refused 'my class C { }; multi sub g(Int $x) { }; multi sub g(Str $x) { }; g(C)', 'a multi';

taken 'my class C { }; sub g(Any $x) { }; g(C)', 'Any takes it';
taken 'my class C { }; sub g(Mu $x) { }; g(C)', 'Mu takes it';
taken 'my class C { }; sub g(C $x) { }; g(C)', 'its own type takes it';
taken 'my class C is Int { }; sub g(Int $x) { }; g(C)', 'a subclass is its parent';
taken 'my class C { also is Int }; sub g(Int $x) { }; g(C)', 'also with `also is`';
taken 'my class C { }; my class D is C { }; sub g(C $x) { }; g(D)', 'a parent of the program';
taken 'my class C { method Int { 5 } }; sub g(Int(Any) $x) { $x }; sub f { g(C) }', 'a coercion is left to the run';
