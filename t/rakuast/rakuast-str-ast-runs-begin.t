use Test;

# ADR-18342: `Str.AST` compiles the string, so its unit-level `BEGIN`s run
# while `.AST` parses it, once: lowering the tree (`.EVAL`) does not run them
# again, and its DEPARSE still shows them (#18342). Checked against rakudo.

plan 10;

my @*RAN;
my $ast = Q[BEGIN @*RAN.push: 'begin'; 1].AST;
is-deeply @*RAN, ['begin'], 'the BEGIN ran while .AST parsed the string';
$ast.EVAL;
$ast.EVAL;
is-deeply @*RAN, ['begin'], '... and not again when the tree is EVALed';

my $vars = Q[my $y; BEGIN { $y = 3 }; $y].AST;
is $vars.EVAL, 3, 'a value it left in a unit variable is there at run time';
is $vars.DEPARSE, q:to/END/, 'DEPARSE shows the BEGIN as written';
my $y;
BEGIN {
    $y = 3
}
$y
END

throws-like { Q[BEGIN die "boom"; 1].AST }, X::Comp::BeginTime,
    'a BEGIN that dies fails the .AST call';
isa-ok Q[BEGIN 1; 1].AST.statements[0].expression, RakuAST::StatementPrefix::Phaser::Begin,
    'the tree keeps the BEGIN node';

# A BEGIN in value position is not a statement and is unchanged.
is Q[my $n = BEGIN 6 * 7; $n].AST.EVAL, 42, 'a BEGIN in value position';

# A BEGIN in a nested block runs once too (at .AST time on rakudo; at EVAL
# time on mutsu until a later slice of ADR-18342).
@*RAN = ();
Q[{ BEGIN @*RAN.push: 'nested' }; 1].AST.EVAL;
is-deeply @*RAN, ['nested'], 'a nested BEGIN runs once';

# The parse of a string does not run the BEGINs of a module it loads twice.
is Q[use Test; 1].AST.statements.elems, 2, 'a unit with a use still parses';

# Analysis does not execute: --dump-ast prints the BEGIN without running it.
my $proc = run $*EXECUTABLE, '--dump-ast', '-e', 'BEGIN note "SHOULD-NOT-RUN"', :out, :err;
nok $proc.err.slurp(:close).contains('SHOULD-NOT-RUN'), '--dump-ast runs no BEGIN';
$proc.out.slurp(:close);
