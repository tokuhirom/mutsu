use lib 't/lib';
use Test;

# A slang `routine-declarator`'s action works on the method the class
# installs: the installed method is the object the action mixed a role into,
# also when the slang's roles are lexical to its module (#17008). Checked
# against rakudo (RakuAST frontend).
#
# The action runs where rakudo runs it, at parse time, only once packages
# compose at parse time too (ADR-19959): until then it is replayed when the
# unit runs (#19948), and the assertions that a parse-time BEGIN sees its
# effects come back with that change.

use ParseTimeDeclaratorSlang;

plan 5;

class Greeter {
    counted hello { 'hi' }
    counted bye { 'bye' }
}

my $hello = Greeter.^find_method('hello');
ok $hello.can('count'), 'the installed method is the object the action mixed into';
is $hello.count, 1, 'with the attribute the action wrote';
is Greeter.^find_method('bye').count, 1, 'each method its own';
is Greeter.hello, 'hi', 'the method runs';
ok $hello === Greeter.^find_method('hello'), 'and keeps its identity';
