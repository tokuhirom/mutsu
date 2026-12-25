use v6;
use Test;

# What an inline package exports, and where an exported routine is visible
# (#24161).

plan 22;

sub undeclared($code, $name, $desc) {
    throws-like $code, X::Undeclared::Symbols, $desc, message => /<$name>/;
}

# An exported routine is in scope where it is declared and where it is imported.
undeclared 'module A1 { sub f1 is export { 3 } }; f1()', 'f1', 'no import, no routine';
undeclared 'class A2 { sub f2 is export { 3 } }; f2()', 'f2', 'nor out of a class';
undeclared 'module A3 { sub f3 is export(:x) { 3 } }; import A3; f3()', 'f3', 'a tag that is not imported';
undeclared 'module A4 { sub f4 is export { 3 } }; { import A4; f4() }; f4()', 'f4', 'an import ends with its block';
is EVAL('module A5 { sub f5 is export { 3 }; module I { our sub g { f5() } } }; A5::I::g()'), 3, 'a nested package sees it';
is EVAL('module A6 { sub f6 is export(:x) { 3 } }; import A6 :x; f6()'), 3, 'an imported tag';

# A method is exported out of every package around its class.
is EVAL('module B1 { class N { method m1 is export { 4 } } }; import B1; m1(B1::N)'), 4, 'of a class in a module';
is EVAL('module B2 { role N { method m2 is export { 4 } } }; import B2; m2(5 but B2::N)'), 4, 'of a role in a module';
is EVAL('class B3 { class N { method m3 is export { 4 } } }; import B3; m3(B3::N)'), 4, 'of a class in a class';
is EVAL('module B4 { class N { method m4 is export { 4 } } }; import B4::N; m4(B4::N)'), 4, 'the class itself is imported';
is EVAL('module B5 { class N { method m5 is export(:x) { 4 } } }; import B5 :x; m5(B5::N)'), 4, 'by a tag';
is EVAL('module B6 { class N { method m6($x, :$y) is export { "$x$y" } } }; import B6; m6(B6::N, 1, :y(2))'), '12', 'with arguments';
is EVAL('module B7 { class N { method m7 is export { 4 } } }; B7::EXPORT::DEFAULT::.keys.join'), '&m7', 'in the stash of the module';
throws-like 'module B8 { sub m8 is export { 3 }; class N { method m8 is export { 4 } } }',
    X::Export::NameClash, 'a sub and a method of one name', symbol => '&m8';
throws-like 'module B9 { class N { method m9 is export { 4 } }; class O { method m9 is export { 5 } } }',
    X::Export::NameClash, 'methods of two classes', symbol => '&m9';

# A routine put into the export stash by hand.
{
    module C1 { BEGIN { EXPORT::DEFAULT::<&s1> := sub { 5 } } }
    import C1;
    is s1(), 5, 'bound at BEGIN time';
}
{
    module C2 { BEGIN { EXPORT::tag::<&s2> := sub { 5 } } }
    import C2 :tag;
    is s2(), 5, 'under a tag';
}
{
    module C3 { package EXPORT { package DEFAULT { our sub s3 { 5 } } } }
    import C3;
    is s3(), 5, 'an `our sub` of the stash';
    is C3::EXPORT::DEFAULT::.keys.join, '&s3', 'which lists it';
}
module C5 {
    BEGIN { EXPORT::DEFAULT::<&s5> := sub { 5 } }
    module N { BEGIN { EXPORT::DEFAULT::<&s5> := sub { 6 } } }
}
{ import C5; is s5(), 5, 'the stash of the outer package' }
{ import C5::N; is s5(), 6, 'the stash of the inner package' }

# The name of a class is no export.
undeclared 'module D1 { class K1 { } }; import D1; K1.new', 'K1', 'a class that is not exported';
