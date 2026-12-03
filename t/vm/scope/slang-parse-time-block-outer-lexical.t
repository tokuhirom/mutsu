use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A slang action that compiles a routine at parse time (`.meta-object`, as
# Qwiratry's `wrapper` does) gets code of the unit at the production's
# position: a variable an enclosing scope declares is read and written at
# call time through that scope's latest frame, as rakudo's un-cloned code
# objects are (ADR-19959 §7.2). Checked against rakudo (RakuAST frontend).

use OuterLexicalSlang;

plan 5;

sub count($n) {
    my $count = 0;
    hook { $count++ }
    minted(0)() for ^$n;
    $count
}

is count(2), 2, 'the routine writes the variable of the frame that runs';
is count(3), 3, 'and of a later frame of the same scope';

sub seen() {
    my $value = 'fresh';
    hook { $value }
    minted(1)()
}

is seen(), 'fresh', 'it reads the value the frame assigned';

my $top = 1;
hook { $top += 10 }
minted(2)();
is $top, 11, 'a variable of the unit';
minted(2)();
is $top, 21, 'every call works on the same variable';
