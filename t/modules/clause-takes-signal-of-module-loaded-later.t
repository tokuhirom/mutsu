use v6;
use Test;
use lib $*PROGRAM.parent(2).add('lib');
use ClausesAroundCalls;
use LeavesClauseEarly;

# #25758: the module whose routine leaves the clause is read after the one with
# the clauses. This file must not name the statement, nor anything that reads
# more code while it runs: either would hide the bug.
plan 15;

is run-it(&leave-early), '5', 'run-it';
is in-given(&leave-early), '1', 'in-given';
is do-given(&leave-early), '5', 'do-given';
is in-block(&leave-early), '2', 'in-block';
is do-block(&leave-early), '5', 'do-block';
is in-if(&leave-early), '2', 'in-if';
is in-for(&leave-early), '2', 'in-for';
is do-for(&leave-early), '5,20', 'do-for';
is in-map(&leave-early), '5,20', 'in-map';
is in-while(&leave-early), '2', 'in-while';
is nested(&leave-early), '5', 'nested';
is clo(&leave-early), '5', 'clo';
is hit(&leave-early), 'five,end', 'hit';
is hit2(&leave-early), 'five', 'hit2';
is K.m(&leave-early), 5, 'a method';
