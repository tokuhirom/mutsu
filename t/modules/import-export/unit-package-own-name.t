use v6.d;
use Test;

# The rest of a file behind `unit module X;` is the body of X: a type may have
# the name of the package itself (Bencode, Math::FractionalPart,
# LogP6::ConfigFile).

plan 8;

sub compiles(Str $code, Str $desc) {
    my $ok = try { EVAL $code; True };
    ok $ok, $desc or diag $!;
}

compiles 'unit module UpA; our class UpA { method m { 1 } }; UpA.m', 'a class of the module\'s name';
compiles 'unit module UpB; grammar UpB { token TOP { a } }', 'a grammar';
compiles 'unit module UpC; role UpC { }', 'a role';
compiles 'unit module UpD; subset UpD of Int;', 'a subset';
compiles 'unit module UpE; enum UpE <up-e1 up-e2>;', 'an enum';
compiles 'module UpG { class UpG { } }', 'a braced module';

throws-like 'unit module UpJ; class UpK { }; class UpK { }', X::Redeclaration,
    'two classes in a unit module are refused';
throws-like 'unit module UpL; class UpL { }; class UpL { }', X::Redeclaration,
    'also under the name of the module';
