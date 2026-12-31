use v6;
use Test;
use lib $*PROGRAM.parent(2).add('lib');
use ClausesAroundCalls;

# #25758: the statement is first read while the body with the clause runs.
plan 30;

sub from-string { EVAL 'suc' ~ 'ceed 5' }
is run-it(&from-string), '5', 'run-it';
is in-given(&from-string), '1', 'in-given';
is do-given(&from-string), '5', 'do-given';
is in-block(&from-string), '2', 'in-block';
is do-block(&from-string), '5', 'do-block';
is in-if(&from-string), '2', 'in-if';
is in-for(&from-string), '2', 'in-for';
is do-for(&from-string), '5,20', 'do-for';
is in-map(&from-string), '5,20', 'in-map';
is in-while(&from-string), '2', 'in-while';
is nested(&from-string), '5', 'nested';
is clo(&from-string), '5', 'clo';
is hit(&from-string), 'five,end', 'hit';
is hit2(&from-string), 'five', 'hit2';
is K.m(&from-string), 5, 'a method';

sub from-module { require LeavesClauseEarly <&leave-early>; leave-early() }
is run-it(&from-module), '5', 'run-it';
is in-given(&from-module), '1', 'in-given';
is do-given(&from-module), '5', 'do-given';
is in-block(&from-module), '2', 'in-block';
is do-block(&from-module), '5', 'do-block';
is in-if(&from-module), '2', 'in-if';
is in-for(&from-module), '2', 'in-for';
is do-for(&from-module), '5,20', 'do-for';
is in-map(&from-module), '5,20', 'in-map';
is in-while(&from-module), '2', 'in-while';
is nested(&from-module), '5', 'nested';
is clo(&from-module), '5', 'clo';
is hit(&from-module), 'five,end', 'hit';
is hit2(&from-module), 'five', 'hit2';
is K.m(&from-module), 5, 'a method';
