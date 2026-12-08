use Test;

# An anonymous sub with a definite return value (`--> False`) returns that
# value only when its body falls off the end; a `return X` nested in a block
# returns X, as for a named sub (#20536).

plan 6;

my &f = sub ($x --> False) { if $x { return True } };
is f(1), True, 'a nested return True wins over --> False';
is f(0), False, 'falling off the end answers the definite value';

my &g = sub ($x --> 42) { if $x { return 7 }; my $ = 99 };
is g(1), 7, 'a nested return of a value wins over --> 42';
is g(0), 42, 'the body\'s last value is replaced by --> 42';

my &avail = sub ($p --> False) {
    given $p {
        if .elems > 1 {
            given .[1] { unless .starts-with('-') { return True } }
        }
    }
};
is avail(<-count 42>), True, 'a return deep in given blocks (Getopt::Advance)';
is avail(<-count -v>), False, 'and the definite value when it does not return';
