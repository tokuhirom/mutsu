use Test;

# An error in a BEGIN phaser or an EVAL statement of a class body is the
# program's error (#9927), and a `has` an EVAL of the body declares is
# accepted: the class is composed by then, so nothing comes of it.

plan 10;

throws-like 'class A1 { EVAL q[die "x"] }', X::AdHoc, message => 'x', 'an EVAL statement';
throws-like 'class A2 { BEGIN EVAL q[die "x"] }', X::Comp::BeginTime, 'an EVAL a BEGIN runs';
throws-like 'class A3 { BEGIN { nosuch::x() } }', X::Comp::BeginTime, 'a BEGIN block';
throws-like 'class A4 { EVAL q[die "x"]; CONTROL { } }', X::AdHoc, message => 'x',
    'in a body with a CONTROL block';

my @seen;
class B1 { EVAL q[has $.x; @seen.push("class")] }
ok 'class' ∈ @seen, 'the EVAL runs to its end';
is B1.^attributes.elems, 0, 'and the class has no attribute';
role R1 { EVAL q[has $.x; @seen.push("role")] }
class B2 does R1 { }
ok 'role' ∈ @seen, 'the same in a role body';
class B3 { BEGIN EVAL q[has $.x] }
is B3.new(x => 4).x, 4, 'a BEGIN still adds the attribute';

throws-like 'EVAL q[has $.x]', X::Attribute::NoPackage, 'outside any class it is an error';
throws-like 'class B4 { method m { EVAL q[has $.x] } }; B4.m', X::Attribute::NoPackage,
    'and in a method';
