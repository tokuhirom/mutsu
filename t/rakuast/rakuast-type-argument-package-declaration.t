use Test;

# A package declared as a type argument of a variable declaration's type
# (#22668): `my Positional[my class X1 { }] $t` declares X1 ahead of $t, and
# the type is `Positional[X1]`. `.AST` keeps the declaration as the argument,
# as rakudo does, and EVAL of that tree runs the same.

plan 14;

my Positional[my class X1 { method m { 42 } }] $t;
is $t.^name, 'Positional[X1]', 'the type names the declared class';
is X1.m, 42, 'the class is declared in the enclosing scope';

my Positional[my class X2 { method m { [1, 2] } }] $u;
is-deeply X2.m, [1, 2], 'a class body with brackets ends where its block does';
is $u.^name, 'Positional[X2]', 'the type after a body with brackets';

my Associative[Int, my class K1 { }] $h;
is $h.^name, 'Associative[Int,K1]', 'a declaration after another argument';

my Positional[my role R1 { method r { 'r' } }] $b;
is $b.^name, 'Positional[R1]', 'a role declared as a type argument';
is R1.^name, 'R1', 'the role is declared too';

my Positional[my class X3 { }] $c = Nil;
is $c.^name, 'Positional[X3]', 'a declaration with an initializer';

{
    my Positional[my class Inner { }] $d;
    is $d.^name, 'Positional[Inner]', 'inside a block';
}

my $ast = Q{my Positional[my class X4 { }] $t;}.AST;
my $decl = $ast.statements[0].expression;
isa-ok $decl.type, RakuAST::Type::Parameterized, '.AST keeps the parameterized type';
my $arg = $decl.type.args.args[0];
isa-ok $arg, RakuAST::Class, 'the argument is the class declaration';
is $arg.name.canonicalize, 'X4', 'the declared name';

is EVAL(Q{my Positional[my class X5 { method m { 7 } }] $t; X5.m ~ $t.^name}.AST),
    '7Positional[X5]', 'EVAL of the tree declares the class and the variable';
is EVAL(Q{my Associative[Int, my role R2 { }] $h; $h.^name}.AST),
    'Associative[Int,R2]', 'EVAL of a declaration after another argument';
