use lib 't/lib';
use Test;

# A package whose body runs a declarator slang action composes when the parser
# closes it (ADR-19959). When it stands in a block, its methods still see what
# the block declares, as the methods of any package there do: a `sub
# infix:«>»` that shadows the core operator, a routine, a variable (#20165,
# EEL's `t/28-index-runtime.t`). Checked against rakudo (RakuAST frontend).

use ComposeCollectSlang;
use ComposeCollectHOW;

plan 6;

{
    my $x = 5;
    sub helper { 'h' }
    sub infix:«>»($a, $b) { "my-gt($a,$b)" }
    collector C {
        collected direct { 1 > 2 }
        collected whatever { (* > 100)(5) }
        collected var { $x }
        collected call { helper() }
    }
    is C.direct, 'my-gt(1,2)', "a method applies the block's operator";
    is C.whatever, 'my-gt(5,100)', 'so does a WhateverCode in a method';
    is C.var, 5, "a method reads the block's variable";
    is C.call, 'h', "a method calls the block's routine";
    is C.HOW.collected.join(','), 'direct,whatever,var,call',
        'the package still collected its own routines';
}

is 1 > 2, False, 'outside the block the core operator applies';
