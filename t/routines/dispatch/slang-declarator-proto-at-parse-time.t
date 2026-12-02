use lib 't/lib';
use Test;

# A slang `routine-declarator` can declare a `proto` and its candidates in a
# class (#19949, EEL's `proto pattern`): the installed proto is the
# dispatcher, its candidates and a plain method keep their names, and the
# methods run. Checked against rakudo (RakuAST frontend).
#
# The action runs where rakudo runs it, at parse time, only once packages
# compose at parse time too (ADR-19959). Until then it is replayed when the
# unit runs (#19948). The assertions on what the action did at parse time (a
# parse-time BEGIN sees the names it read; the installed methods are the
# objects it mixed a role into) come back with that change.

use ParseTimeProtoDeclaratorSlang;

plan 3;

class Family {
    proto tagged item {*}
    tagged item:sym<a> { 'a' }
    tagged plain { 'p' }
}

ok Family.^find_method('item').is_dispatcher, 'the installed proto is the dispatcher';
is Family.plain, 'p', 'the method runs';
is Family.^find_method('item:sym<a>').name, 'item:sym<a>', 'and a candidate keeps its name';
