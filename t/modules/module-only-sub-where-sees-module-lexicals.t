use Test;
use lib $*PROGRAM.parent(2).add('lib-only-sub-where-module-lexical');

# From the AWS::Pricing distribution: an `our sub` whose parameter's `where`
# clause calls a module-private sub died with "Unknown function" when called
# from outside the module with that parameter left to its default. Dispatch
# matched the sub against the call in the caller's scope, not the sub's own.
plan 7;

use WhereMod;

is WhereMod::offers(), 'offers[]', 'a defaulted named parameter checks its where in the module scope';
is WhereMod::offers(:region<eu>), 'offers[eu]', 'an explicit named argument still passes';
throws-like { WhereMod::offers(:region<mars>) }, X::TypeCheck::Binding::Parameter,
    'an argument the where rejects still fails';
is WhereMod::pick-one(), 'pick[any]', 'a defaulted positional parameter checks its where in the module scope';
is WhereMod::pick-one('us'), 'pick[us]', 'an explicit positional argument still passes';

module Inline {
    sub h($x) { $x > 0 }
    our sub g($a where { h($a) } = 1) { "g $a" }
}
is Inline::g(), 'g 1', 'an inline module sub sees its lexical in a where on a default';
is Inline::g(3), 'g 3', 'and with an explicit argument';
