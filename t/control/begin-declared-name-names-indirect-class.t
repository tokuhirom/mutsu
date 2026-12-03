use Test;

# ADR-18342 D5 (#18293): `BEGIN my $name = EXPR` runs when the parser reaches
# it and declares `$name` in the unit, so a later `class ::($name)` is named at
# compile time: a bareword naming the class is a type, in the program and in a
# `Str.AST` unit. Checked against rakudo.

plan 7;

BEGIN my $name = 'IndirectlyNamedClass';
class ::($name) { method value { 42 } }
is IndirectlyNamedClass.value, 42, 'a bareword names the indirectly named class';
is $name, 'IndirectlyNamedClass', 'the BEGIN-declared variable keeps its value at run time';

BEGIN my $n = 3;
my $doubled = BEGIN $n * 2;
is $doubled, 6, 'a later BEGIN reads the BEGIN-declared variable';

my $src = Q:to/END/;
BEGIN my $cls = "ViaStrAst";
class ::($cls) { method value { 7 } }
say ViaStrAst.value
END
my $ast = $src.AST;
isa-ok $ast.statements[2].expression.args.args[0].operand, RakuAST::Type::Simple,
    'in a Str.AST unit the bareword is a type';
ok $ast.DEPARSE.contains('say ViaStrAst.value'), 'DEPARSE renders the bareword as written';

my @*RAN;
my $once = Q[BEGIN my $x = @*RAN.push('x').elems; $x].AST;
$once.EVAL;
is $once.EVAL, 1, 'EVAL writes the value the BEGIN gave';
is @*RAN.elems, 1, '... without running its expression again';
