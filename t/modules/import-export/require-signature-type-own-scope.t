use Test;

# A module loaded by `require` inside a routine resolves its signatures' type
# names in its own scope, not through the requiring code's imports (#20534).

plan 3;

use lib 't/lib';
use RequireSigOwnScope::Caller;

is call-make(), 'Style', 'the parameter constraint accepts the module\'s own Style';
is gen-signature(), 'Style', 'the parameter type is the module\'s own Style';
is own-style(), 7, 'the caller\'s own Style is still its import';
