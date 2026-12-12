use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A slang's `sigilless-variable` token runs as written (ADR-15762 §2.7): the
# parser asks the slang host where the token's match ends instead of guessing
# from the token's source. The fixture's token accepts only `v_` names, reads
# `$*IN-DECL` and refuses one name itself.

plan 6;

use SigillessPrefixSlang;

my v_a = 42;
is v_a, 42, 'a name the token accepts declares a variable';

my Int v_n = 7;
is v_n + v_a, 49, 'after a type constraint as well';

my $s = 'sigiled';
is $s, 'sigiled', 'a sigiled declaration is unchanged';

# An EVAL string is its own unit: it activates the slang itself.
eval-dies-ok q:to/CODE/, 'a name outside the token is not a sigilless declaration';
    use lib 't/lib'; use SigillessPrefixSlang;
    my plain = 1;
    CODE

eval-dies-ok q:to/CODE/, 'a name the token refuses itself is not declared';
    use lib 't/lib'; use SigillessPrefixSlang;
    my v_sub = 1;
    CODE

is EVAL(q:to/CODE/), 5, 'the slang applies inside an EVAL that uses it';
    use lib 't/lib'; use SigillessPrefixSlang;
    my v_x = 5;
    v_x
    CODE
