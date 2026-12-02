use Test;

# #19934: a block that imports a multi family and also declares a `multi`
# of that name itself dispatches over the imported and the block's own
# candidates only. The import is the module's family (rakudo: its proto),
# which the block's `multi` joins and which hides the enclosing unit's
# family of the name. A callee written outside the block still sees the
# outer family, and a closure keeps the block's family after it exits.
plan 15;

use lib 't/lib';

multi sub uibo-g(Num $a) { "outer-num" }
multi sub infix:<+&+>(Num $a, Num $b) { "outer-op-num" }
sub outer-caller($x) { uibo-g($x) }

my $n = 1e0;
my &kept;
my &kept-op;
{
    use UseInBlockOwnMulti;
    is uibo-g(1), 'imported-int', 'the imported candidate';
    is uibo-g(0.5), 'block-rat', 'the block\'s own candidate';
    is (try uibo-g($n)) // 'hidden', 'hidden', 'the outer family is hidden in the block';
    is outer-caller($n), 'outer-num', 'a callee written outside the block still sees it';
    is (1 +&+ 2), 'imported-op-int', 'an imported user operator candidate';
    is (0.5 +&+ 0.25), 'block-op-rat', 'the block\'s own operator candidate';
    is (try $n +&+ $n) // 'hidden', 'hidden', 'the outer operator family is hidden in the block';
    multi sub uibo-g(Rat $a) { "block-rat" }
    multi sub infix:<+&+>(Rat $a, Rat $b) { "block-op-rat" }
    &kept = -> $x { uibo-g($x) };
    &kept-op = -> $x, $y { $x +&+ $y };
}
is kept(0.5), 'block-rat', 'a closure keeps the block\'s candidate';
is kept(2), 'imported-int', 'and the imported one';
is (try kept($n)) // 'hidden', 'hidden', 'and the outer family stays hidden in it';
is kept-op(0.5, 0.25), 'block-op-rat', 'a closure keeps the block\'s operator candidate';
is (try kept-op($n, $n)) // 'hidden', 'hidden', 'and the outer operator family stays hidden';
is uibo-g($n), 'outer-num', 'the outer family is back after the block';

{
    multi sub uibo-g(Rat $a) { "plain-block-rat" }
    is uibo-g($n), 'outer-num', 'a block with no import extends the outer family';
    is uibo-g(0.5), 'plain-block-rat', 'with its own candidate';
}
