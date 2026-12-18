use Test;
use MONKEY-SEE-NO-EVAL;

plan 6;

# An EVAL that calls its caller's routines, run many times, keeps finding
# the caller's routines; one that declares a same-named routine does not leak
# it; a block's own `my sub` still drops at block exit (#22586).

sub outer-f($n) { $n * 2 }
my sub postfix:<!>(Int $n) { [*] 1 .. $n }

my $sum = 0;
$sum += "outer-f($_) + 3!".EVAL for ^5;
is $sum, 50, 'repeated EVALs call the caller sub and operator';

is EVAL('sub outer-f($n) { "inner" }; outer-f(1)'), 'inner', 'an EVAL may declare its own same-named sub';
is outer-f(4), 8, 'the caller still sees its own sub after that EVAL';
is "outer-f(5)".EVAL, 10, 'a later EVAL sees the caller sub again';

{
    my sub outer-f($n) { 'block' }
    is outer-f(1), 'block', 'a block-local my sub shadows';
}
is "outer-f(6)".EVAL, 12, 'after the block, EVAL resolves the outer sub';
