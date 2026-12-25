use Test;

# What rakudo refuses while it parses (#23757).
plan 52;

# Operators of the list infix level do not mix.
for '1 X 5 minmax 7', '1 minmax 5 X 7', '1 Z 2 minmax 4', '1 ... 3 minmax 4', '1 minmax 3 ... 4' {
    throws-like "($_)", X::Syntax::NonListAssociative, $_;
}
for '1 ... 3 X 4', '1 X 3 ... 4', '1, 2 ... 4 Z 5' {
    throws-like "my \$s = ($_)", X::Syntax::NonListAssociative, "$_ in parentheses";
}
is-deeply (1 minmax 5 minmax 7), 1..7, 'one operator goes on';
is ((1 ... 3) Z 4..6).gist, '((1 4) (2 5) (3 6))', 'parentheses tell them apart';

# The default of a parameter is tighter than item assignment.
for '1 ... 5', '1 X 5', '1 minmax 5', '1 Zx 5', '1 and 5', '1 andthen 5', '"a" => 2', '$*a = 3', '1 ==> say()' {
    throws-like 'sub f($x = ' ~ $_ ~ ') { }', X::Syntax::Malformed, "a default of $_";
}
throws-like 'my &f = -> $x = 1 ... 5 { $x }', X::Syntax::Malformed, 'in a pointy block';
throws-like 'role R[$x = 1 X 3] { }', X::Syntax::Malformed, 'in a role';
throws-like 'sub f($x where 1 Z 2) { }', X::Syntax::Malformed, 'a where clause too';
{
    sub pair($x = a => 5) { $x }
    is-deeply pair(), (a => 5), 'a pair with a bare name is a term';
    sub cond($x = 0 ?? 1 !! 2 || 3) { $x }
    is cond(), 2, 'a conditional is tight enough';
    sub loose($x = not 1) { $x }
    is-deeply loose(), False, 'and so is a prefix not';
    sub list($x = (1 ... 3), @y = [1, 2 ... 4]) { ($x, @y) }
    is list().gist, '((1 2 3) [1 2 3 4])', 'inside brackets anything goes';
    sub inner($x = my $y = 5) { $x }
    is inner(), 5, 'a declaration has its own initializer';
    sub both($x where * > 0 = 5) { $x }
    is both(), 5, 'a where clause and a default';
    sub max-of($x = max 1, 5, 3) { $x }
    is max-of(), 5, 'the commas of a list operator';
}

# A version takes no import list.
throws-like 'use v6, 5; 1', X::Syntax::InfixInTermPosition, 'use v6, 5', infix => ',';

# A type declared twice in one package, wherever.
for 'enum E1 <a>; enum E1 <b>',
    '{ enum E2 <a> }; { enum E2 <b> }',
    'enum E3 <a>; sub f { enum E3 <b> }',
    'class C1 { }; { class C1 { } }',
    'class C2 { }; { enum C2 <b> }',
    'class C3 { }; module C3 { }',
    'class C4 { class B { } }; class C4::B { }',
    'subset S1 of Int; { subset S1 of Str }',
    'enum E4 <a4>; class a4 { }' {
    throws-like "$_", X::Redeclaration, $_;
}
for 'class D1 { ... }; { class D1 { } }; 1',
    'role D2 { }; { role D2[$x] { } }; 1',
    'package D3 { }; package D3 { }; class D3 { }; 1',
    'class D4 { }; { my class D4 { } }; 1',
    'module D5 { enum E <a> }; module D6 { enum E <a> }; 1',
    'class D7::B { }; class D7 { }; 1' {
    is EVAL($_), 1, $_;
}

# The backtrack controls that are not implemented.
throws-like '/a :: b/', X::Comp::AdHoc, ':: in a regex', message => /'::' \s 'not yet implemented'/;
throws-like '/a ::: b/', X::Comp::AdHoc, '::: in a regex', message => /':::' \s 'not yet implemented'/;

# What follows a parameter ends the signature or is malformed.
for 'sub f($x 5) { }', 'method m($x*) { }', 'my &f = -> $x 5 { }', 'role R[$x 5] { }', 'say sub ($x 5) { }' {
    throws-like $_, X::Syntax::Malformed, $_;
}
