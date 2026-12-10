use Test;

# ADR-20414 (#20166, #20953): a top-level `BEGIN` of a `Str.AST` unit that
# reads `$*CU` runs while `.AST` parses the unit, as the program's and a string
# EVAL's do. Its `$*CU` is the `.AST` unit being built, and the check code it
# queues runs at the end of the `.AST` compile, after the unit's CHECK phasers,
# not when the tree is EVALed later. Every expectation is what rakudo prints.

plan 7;

my @log;
my $ast = Q|BEGIN { @log.push("begin"); $*CU.add-check-code({ @log.push("check") }) }; @log.push("main");|.AST;
@log.push("after-AST");
is-deeply @log, ["begin", "check", "after-AST"], 'the BEGIN and its check code run at .AST';
EVAL $ast;
is-deeply @log, ["begin", "check", "after-AST", "main"], 'EVAL of the tree runs neither again';

my @elems;
Q|BEGIN { my $cu = $*CU; @elems.push($cu.statement-list.statements.elems); $cu.add-check-code({ @elems.push($cu.statement-list.statements.elems) }) }; @log.push(1); @log.push(2);|.AST;
is @elems[0], 0, 'at BEGIN time the .AST unit has no statements yet';
is @elems[1], 3, 'the $*CU the BEGIN kept holds the unit\'s statements at CHECK time';

my @order;
my $cu = Q|BEGIN { $*CU.add-check-code({ @order.push("a") }); $*CU.add-check-code({ @order.push("b") }) }; CHECK { @order.push("chk") }; @order.push("main")|.AST(:compunit);
isa-ok $cu, RakuAST::CompUnit, '.AST(:compunit) still answers a CompUnit';
is-deeply @order, ["chk", "b", "a"], 'CHECK phasers first, then the check code, last queued first';

my @never;
try Q|BEGIN { $*CU.add-check-code({ @never.push("x") }) }; 1 +;|.AST;
is-deeply [$!.^name, |@never], ["X::Comp::AdHoc"], 'a unit that fails to parse runs no check code';
