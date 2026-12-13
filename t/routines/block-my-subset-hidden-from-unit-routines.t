use Test;

# A mainline block's `my subset` is the block's own type: a unit-level
# routine the block calls keeps resolving the spelling to the unit's
# subset, in its body, its parameters and after the block (ADR-20766, #21848).

plan 12;

subset Pos of Int where * > 0;
subset Neg of Int where * < 0;
enum Color <red green>;
constant C = "top";

sub body-check($v) { $v ~~ Pos }
sub param-check(Neg $x) { "neg $x" }
sub reads-all() { (C, red.Str, 5 ~~ Pos) }

is body-check(5), True, 'unit routine sees the unit subset before the block';

{
    my subset Pos of Int where * < 0;
    my subset Neg of Int where * > 0;
    my enum Color <blue>;
    my constant C = "inner";

    is body-check(5), True, 'a body check names the unit subset inside the block';
    is param-check(-2), 'neg -2', 'a parameter type names the unit subset inside the block';
    is-deeply reads-all(), ("top", "red", True), 'enum, constant and subset all keep the unit view';
    is 5 ~~ Neg, True, 'the block itself sees its own subset';
    is (-1 ~~ Pos), True, 'the block itself sees its own subset (2)';
    is (C, blue.Str).join(","), "inner,blue", 'the block sees its own constant and enum';
    my Pos $q = -1;
    is $q, -1, 'a typed variable in the block uses the block subset';
}

is body-check(5), True, 'the unit subset is back after the block';
is param-check(-3), 'neg -3', 'the unit parameter type is back after the block';
is 5 ~~ Pos, True, 'the mainline sees the unit subset after the block';

for 1..2 {
    my subset Neg of Str;
    is param-check(-1), 'neg -1', 'a loop body subset does not reach the unit routine' if $_ == 2;
}
