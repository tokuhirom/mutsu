use Test;

# Refusals and defaults of class and role declarations (#23646).

plan 31;

sub refused($code, $type, $message, $what) {
    throws-like $code, $type, :$message, $what;
}

refused 'my class A { my method m { 1 }; my method m { 2 } }', X::Redeclaration,
    /'Redeclaration of method ' "'m'"/, 'my method twice';
refused 'my class A { our method m { 1 }; our method m { 2 } }', X::Redeclaration,
    /'Redeclaration of method ' "'m'"/, 'our method twice';
refused 'my role R { my method m { 1 }; my method m { 2 } }', X::Redeclaration,
    /'Redeclaration of method ' "'m'"/, '... in a role';
lives-ok { EVAL 'my class A { my method m { 1 }; method m { 2 } }' }, 'my method beside a method';
lives-ok { EVAL 'my class A { my multi method m { 1 }; my multi method m($x) { 2 } }' },
    'my multi methods';

refused 'my class A { multi method m { 1 }; multi submethod m($x) { 2 } }', X::Method::Duplicate,
    /"already has a submethod 'm'"/, 'multi submethod after a multi method';
refused 'my class A { multi submethod m($x) { 2 }; multi method m { 1 } }', X::Method::Duplicate,
    /"already has a method 'm'"/, 'multi method after a multi submethod';
refused 'my class A { multi submethod m($x) { 2 }; method m { 1 } }', X::Method::Duplicate,
    /"already has a submethod 'm'"/, 'multi submethod beside a method';
lives-ok { EVAL 'my role R { multi submethod m($x) { 2 }; multi method m { 1 } }' },
    'a role may hold both';
{
    my class S { multi submethod m { 1 }; multi submethod m($x) { 2 } }
    is-deeply (S.m, S.m(1)), (1, 2), 'multi submethods dispatch';
}

refused 'my class C is foo(3) { }', X::Inheritance::UnknownParent, /foo/, 'an unknown trait with a value';
lives-ok { EVAL 'my class C is rw(3) { }' }, 'is rw with a value';
refused 'my Array[Int:Q] $a', X::InvalidTypeSmiley, /Q/, 'an invalid smiley in brackets';
refused 'my $b = -> Int:Q $a { }', X::InvalidTypeSmiley, /Q/, '... of a pointy block parameter';
throws-like 'my role R[Int $x] { }; R["a"].new', X::Role::Parametric::NoSuchCandidate,
    message => /"No appropriate parametric role variant available for 'R'"/, 'no candidate';

{
    my role R { has $.a = $?ROLE.^name; has $.b = $?CLASS.^name; has $.c = ::?CLASS.^name }
    my class A does R { }
    is A.new.a, 'R', '$?ROLE in an attribute default';
    is A.new.b, 'A', '$?CLASS in one';
    my $mixed = 3 but R;
    is $mixed.a, 'R', '$?ROLE of a mixed-in role';
    is $mixed.c, 'Int+{R}', '::?CLASS of a mixed-in role';
}

{
    my class A { has $.x = 1; has $.y = 9 }
    my class B is A { has $.x = 2 }
    is B.new.raku, 'B.new(x => 2, x => 1, y => 9)', '.raku lists the attribute of each class';
    is B.new.gist, 'B.new(x => 2, x => 1, y => 9)', '... and so does .gist';
    is B.new(x => 5).raku, 'B.new(x => 5, x => 5, y => 9)', 'a named argument sets both';
    my class C { has $.x = 1 }
    my class D is C { has $!x = 2 }
    is D.new.raku, 'D.new(x => 1)', 'a private one does not hide the parent one';
}

{
    my class A { has Int $.w is rw }
    my class B is A { }
    my $b = B.new;
    $b.A::w = 4;
    is $b.w, 4, 'a qualified store';
    throws-like { $b.A::w = 'x' }, X::TypeCheck::Assignment, 'its type is checked';
    is $b.w, 4, '... and the value stays';
    my role R { has $.v is rw }
    my class E does R { }
    throws-like { E.new.R::v = 4 }, X::Method::InvalidQualifier, 'a role is no qualifier';
}

{
    my class H is Hash { }
    my $h = H.new;
    $h<a> = 1;
    ok $h.default =:= Any, '.default of a Hash subclass';
    nok $h<b>.defined, 'a missing key';
    my class I is Hash[Int] { }
    ok I.new.default =:= Int, '.default of a typed one';
    my class K is Hash { method default { 4 } }
    is K.new.default, 4, 'its own method wins';
}
