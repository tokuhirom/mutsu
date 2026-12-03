use Test;
use nqp;

# ADR-18342 D6 (#19127): the end of the compile `Str.AST` makes runs the
# string's CHECK phasers, newest first, with `$*CU` the unit's tree, and
# `.AST` returns the tree they rewrote. Lowering the tree does not run them
# again. Checked against rakudo.

plan 7;

my @*SEEN;
my $ast = Q[CHECK @*SEEN.push: 'check'; INIT @*SEEN.push: 'init'; 1].AST;
is-deeply @*SEEN, ['check'], 'CHECK ran at .AST time, INIT did not';
$ast.EVAL;
is-deeply @*SEEN, ['check', 'init'], 'EVAL runs INIT, not CHECK again';

@*SEEN = ();
Q[CHECK @*SEEN.push: 1; CHECK @*SEEN.push: 2; 1].AST;
is-deeply @*SEEN, [2, 1], 'CHECK phasers run newest first';

my $rewritten = Q:to/END/.AST;
use nqp;
CHECK {
    my $n := $*CU.statement-list.statements[2].expression;
    nqp::bindattr(nqp::decont($n), RakuAST::Literal, '$!value', 42);
}
41
END
is $rewritten.statements[2].expression.value, 42, '.AST returns the tree CHECK rewrote';
is $rewritten.EVAL, 42, '... and the tree runs as rewritten';

throws-like { Q[CHECK die "x"; 1].AST }, X::Comp::BeginTime,
    'a CHECK that dies fails the .AST call';

# A CHECK that names a routine of the unit keeps running when the tree is
# EVALed (the unit has not run at .AST time on mutsu), but runs once.
@*SEEN = ();
Q[sub f { 'f' }; CHECK @*SEEN.push: f(); 1].AST.EVAL;
is-deeply @*SEEN, ['f'], 'a CHECK naming a unit routine runs once';
