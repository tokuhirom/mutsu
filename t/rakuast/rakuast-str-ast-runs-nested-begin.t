use Test;

# ADR-18342 slice 4: `Str.AST` runs a `BEGIN` nested in a block, a routine or
# a package body when the parser reaches it, as rakudo does, and lowering the
# tree does not run it again. A unit's own variable shadows the caller's of
# the same name in a BEGIN (D2). Checked against rakudo.

plan 10;

my @*LOG;

my $block = Q[{ BEGIN @*LOG.push("block") }; 1].AST;
is-deeply @*LOG, ["block"], 'a BEGIN in a bare block runs during .AST';

my $class = Q[class NestedBeginClass { BEGIN @*LOG.push("class") }].AST;
is-deeply @*LOG, ["block", "class"], 'a BEGIN in a class body runs during .AST';

my $sub = Q[sub nested-begin-sub { BEGIN @*LOG.push("sub"); 1 }].AST;
is-deeply @*LOG, ["block", "class", "sub"], 'a BEGIN in a routine body runs during .AST';

$block.EVAL;
$class.EVAL;
$sub.EVAL;
is-deeply @*LOG, ["block", "class", "sub"], 'EVAL of the trees does not run them again';

@*LOG = ();
my $order = Q[{ BEGIN @*LOG.push(1) }; BEGIN @*LOG.push(2)].AST;
is-deeply @*LOG, [1, 2], 'nested and top-level BEGINs run in source order';

@*LOG = ();
Q[BEGIN @*LOG.push(1); BEGIN @*LOG.push(2)].AST;
is-deeply @*LOG, [1, 2], 'a BEGIN after one that ran during .AST runs too';

ok $block.DEPARSE.contains('BEGIN'), 'DEPARSE still shows the nested BEGIN';

my $x = "caller";
my $*SEEN;
Q[my $x = 3; BEGIN $*SEEN = $x // "undef"].AST;
is $*SEEN, "undef", 'a unit variable shadows the caller variable of the same name';
my $typed = Q[my Int $x; BEGIN $*SEEN = $x // "undef"].AST;
$typed.EVAL;
is $*SEEN, "undef", '... a typed unit variable too';
Q[BEGIN $*SEEN = $x].AST;
is $*SEEN, "caller", 'a BEGIN still reads a caller variable the unit does not declare';
