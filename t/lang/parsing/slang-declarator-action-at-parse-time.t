use lib 't/lib';
use Test;

# A slang `routine-declarator`'s action runs once, when the parser reaches
# the production, in the interpreter that runs the program (ADR-19903): the
# method the class installs is the object the action mixed a role into, also
# when the slang's roles are lexical to its module, which a replay of the
# action in the unit could not name (#17008). Its package composes when the
# parser closes it (ADR-19959). Checked against rakudo (RakuAST frontend).

use ParseTimeDeclaratorSlang;

plan 7;

class Greeter {
    counted hello { 'hi' }
    counted bye { 'bye' }
}

my $at-begin;
BEGIN $at-begin = @ParseTimeDeclaratorSlang::seen.join(',');

is $at-begin, 'counted,counted', 'a BEGIN after the productions sees what their actions did';
is @ParseTimeDeclaratorSlang::seen.join(','), 'counted,counted',
    'each action ran once';

my $hello = Greeter.^find_method('hello');
ok $hello.can('count'), 'the installed method is the object the action mixed into';
is $hello.count, 1, 'with the attribute the action wrote';
is Greeter.^find_method('bye').count, 1, 'each method its own';
is Greeter.hello, 'hi', 'the method runs';
ok $hello === Greeter.^find_method('hello'), 'and keeps its identity';
