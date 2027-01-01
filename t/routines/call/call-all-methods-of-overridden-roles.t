use Test;
plan 8;

# `.*` and `.+` leave out the method of a role that the class overrides,
# whatever the two signatures are (#26053).

{
    my role R { method m(Int $a) { 'r' } }
    my class C does R { method m($a) { 'C' } }
    is-deeply C.new.*m(1), ('C',), '.* on an object';
    is-deeply C.new.+m(1), ('C',), '.+ on an object';
    is-deeply C.*m(1), ('C',), '.* on a type object';
    is C.new.R::m(1), 'r', "the role's method can be named";

    my class P { method m($a) { 'P' } }
    my class D is P does R { method m($a) { 'D' } }
    is-deeply D.new.*m(1), ('D', 'P'), 'the parent still answers';
}

{
    my role R { method m(Int $a) { 'r' } }
    my role S { method m(Str $a) { 's' } }
    my class C does R does S { method m($a) { 'C' } }
    is-deeply C.new.*m(1), ('C',), 'two roles with a method each';
    my class D is R { method m($a) { 'D' } }
    is-deeply D.new.*m(1), ('D', 'r'), 'a role as a parent class answers';
}

{
    my role R { multi method m(Int $a) { 'r' } }
    my class C does R { multi method m($a) { 'C' } }
    is-deeply C.new.*m(1), ('r',), 'a multi joins the candidates of the class';
}
