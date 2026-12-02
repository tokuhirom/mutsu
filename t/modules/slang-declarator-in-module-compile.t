use lib 't/lib';
use Test;

# A module whose own compile uses a `routine-declarator` slang runs the
# slang's action once, in the interpreter that loads it, and installs the
# method the action worked on (ADR-19903): also when the slang's roles are
# lexical to its module, which a replay of the action could not name.
# Checked against rakudo (RakuAST frontend).

use ParseTimeDeclaratorUser;

plan 4;

my $hello = Greeter.^find_method('hello');
ok $hello.can('count'), 'the method the module installs is the object the action mixed into';
is $hello.count, 1, 'with the attribute the action wrote';
is Greeter.hello, 'hi', 'the method runs';
is @ParseTimeDeclaratorSlang::seen.elems, 1, 'the action ran once';
