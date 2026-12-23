use Test;

# `temp` on a module's file-scope `my` inside a sub the module exports (or an
# `our sub` of an in-file `module`) is restored when the sub returns. The
# variable lives in the module's store, not in the sub's call frame, and the
# restore used to miss it (#20696, Typesafe::XHTML::Writer's `(temp
# $indent) += 2`).

plan 8;

use lib 't/lib-temp-module-lexical';
use TempModLex;

is tm-nest(tm-nest(), tm-nest()), '222', 'temp += restores between nested calls';
is tm-set(), 5, 'temp = sets the value inside the call';
is tm-get(), 0, 'and the module variable is restored after it';

module M {
    my $indent = 0;
    our sub nest(*@c) { temp $indent += 2; @c.join ~ $indent }
    our sub set() { temp $indent = 5; $indent }
    our sub get() { $indent }
}

is M::nest(M::nest(), M::nest()), '222', 'an in-file module: temp += restores';
is M::set(), 5, 'an in-file module: temp = sets the value';
is M::get(), 0, 'an in-file module: the variable is restored';

my $i = 0;
sub f(*@c) { temp $i += 2; @c.join ~ $i }
is f(f(), f()), '222', 'a mainline lexical still restores';

# A plain positional parameter takes the light call, which restores on its own.
is (^3).map({ tm-nest-one(tm-nest-one(1)) ~ tm-set-one(1) ~ tm-get() }).join(' '),
    '12250 12250 12250', 'a sub with a plain parameter restores a module variable';
