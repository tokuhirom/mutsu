use v6;
use lib $?FILE.IO.parent(3).add('lib-role-param-imported-enum').Str;
use Test;
use RoleParamKind;

# A role parameter naming an enum key the declaring scope imported selects a
# value-dispatched candidate, as a locally declared enum's key does (#20468).
# It was rejected as an invalid type (#20626).

plan 7;

role Local[ASSET] { method kind { 'asset' } }
role Local[COMMODITY] { method kind { 'commodity' } }

is Local[ASSET].new.kind, 'asset', 'imported enum key in a role parameter: first candidate';
is Local[COMMODITY].new.kind, 'commodity', 'imported enum key in a role parameter: second candidate';

class C does Local[COMMODITY] { }
is C.new.kind, 'commodity', 'a class composes the value-selected candidate';

# Declared in a module that imported the enum; instantiated here.
{
    use RoleParamAmount;
    is Amount[ASSET].new.kind, 'asset', 'module role, first candidate';
    is Amount[COMMODITY].new.kind, 'commodity', 'module role, second candidate';
}

constant ONE = 1;
role Lit[ONE] { method n { 'one' } }
role Lit[Int $x] { method n { "int $x" } }
is Lit[1].new.n, 'one', 'a constant in a role parameter is a value';
is Lit[2].new.n, 'int 2', 'a non-matching value takes the typed candidate';
