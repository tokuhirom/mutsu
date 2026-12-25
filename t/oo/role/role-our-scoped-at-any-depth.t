use v6;
use Test;

# The package a role body declares into is known only when the role is
# composed, so nothing in it, at any depth, may declare into that package.

plan 21;

for (
    'role R { method m { our $x = 1 } }' => 'variable',
    'role R { if 1 { our $x = 1 } }' => 'variable',
    'role R { my $f = { our $x = 1 } }' => 'variable',
    'role R { method m($a = our $x) { } }' => 'variable',
    'role R { token t { { our $x } } }' => 'variable',
    'role R { { our sub f { } } }' => 'sub',
    'role R { method m { constant x = 1 } }' => 'constant',
    'role R { method m { class C { } } }' => 'class',
    'role R { method m { role Q { } } }' => 'role',
    'role R { grammar G { } }' => 'grammar',
    'role R { package P { } }' => 'package',
    'role R { module P { } }' => 'module',
    'role R { method m { enum E <a b> } }' => 'enum',
    'role R { method m { subset S of Int } }' => 'subset',
) -> (:key($code), :value($declaration)) {
    throws-like $code, X::Declaration::OurScopeInRole, :$declaration, $code;
}

for 'role R { my class C { our $x = 1 } }',
    'role R { my class C { class D { } } }',
    'role R { enum <a b> }',
    'role R { my constant x = 1 }',
    'role R { method m { my $m = anon class Foo { } } }',
    'role R { my $d = (role { }) }',
    'class C { method m { our $x = 1 } }' {
    lives-ok { EVAL $_ }, "$_ is allowed";
}
