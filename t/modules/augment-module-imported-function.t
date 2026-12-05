use Test;
use lib 't/lib';
use AugmentImportedMethod;

plan 1;

is {}.imported-helper(41), 42,
    'an augmented method resolves imports from its declaring module';
