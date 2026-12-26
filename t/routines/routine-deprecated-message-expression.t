use v6;
use Test;

# #24491: the argument of `is DEPRECATED` is evaluated for a `my sub` in a
# routine and in a pointy block too.

plan 2;

sub in-routine() {
    my sub old-one is DEPRECATED("new thing".uc) { 1 }
    old-one;
    Deprecation.report // ''
}
like in-routine(), /'NEW THING'/, 'in a routine';

my &in-pointy = -> $ {
    my sub old-two is DEPRECATED("other thing".uc) { 1 }
    old-two;
    Deprecation.report // ''
};
like in-pointy(1), /'OTHER THING'/, 'in a pointy block';
