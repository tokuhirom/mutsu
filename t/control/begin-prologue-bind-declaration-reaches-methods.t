use Test;

# A binding declaration (`my $x := ...`) ahead of a class, with a BEGIN-time
# statement (a `constant`, a `use`, an anonymous class) after the class: the
# class's methods see what the declaration bound (#22174).

plan 9;

my &f := -> { "x" };
my $s := 42;
my @a := (1, 2);
my %h := Map.new((a => 1));
my Int $i := 7;

class K {
    method f { f() }
    method s { $s }
    method a { @a }
    method h { %h }
    method i { $i }
}

is K.f, 'x', 'a bound code variable';
is K.s, 42, 'a bound scalar';
is K.a.WHAT, List, 'a bound array keeps the bound List';
is K.h.WHAT, Map, 'a bound hash keeps the bound Map';
is K.i, 7, 'a typed bound scalar';

dies-ok { $s = 5 }, 'the bound scalar stays immutable';
throws-like 'my Int $t := "s"; constant D = 1;', X::TypeCheck::Binding,
    'a typed binding declaration still type-checks';

my $anon = class { method t { 1 } };
is $anon.t, 1, 'the anonymous class works';

constant C = 1;
is C, 1, 'the constant after the class';
