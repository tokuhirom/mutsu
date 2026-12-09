use v6;
use Test;

# A BEGIN in a block or a routine reaches a lexical class (`my class K`) of
# the scope around it at parse time, as on rakudo: the parse composes the
# class under its declaration-site key (ADR-0047 D1), so two same-named
# lexical classes of different scopes stay two types, and the unit's
# declaration adopts the composed class (ADR-20414).

plan 8;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close)
}

is run-code('{ my class K { method m { 7 } }; BEGIN say K.m }; 1 +;'),
    "7\n", 'a nested BEGIN calls a method of its block\'s class at parse time';

is run-code('sub f { my class K { has $.a = 1; method m { 42 } }; BEGIN say K.new.a; K }; 1 +;'),
    "1\n", 'a routine\'s class builds an instance at parse time';

is run-code('my class T { method m { 9 } }; BEGIN say T.m; 1 +;'),
    "9\n", 'a lexical class of the unit\'s top level too';

is run-code('sub f { my class K { method m { 42 } }; K }; say f().m; say f() === f()'),
    "42\nTrue\n", 'the unit adopts the composed class: every call has the same type';

is run-code('{ my class K { method m { 1 } }; BEGIN say K.m; say K.m }; { my class K { method m { 2 } }; BEGIN say K.m; say K.m }'),
    "1\n2\n1\n2\n", 'two same-named lexical classes of sibling blocks stay two types';

is run-code('sub f($x) { my class K { method m { $x } }; K.m }; say f(3); say f(4)'),
    "3\n4\n", 'its methods close over the frame of each call';

is run-code('{ my class K { method m { "outer" } }; { my class K { method m { "inner" } }; BEGIN say K.m } }'),
    "inner\n", 'the innermost declaration of the name wins';

is run-code('my class K { method m { "top" } }; { BEGIN say K.m; say K.^name }'),
    "top\nK\n", 'a nested BEGIN reaches a lexical class of the unit\'s top level';
