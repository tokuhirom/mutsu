use v6;
use Test;

# #24491: what a block declares is visible in an EVAL under `try`, and in a
# closure that left the block.

plan 3;

{
    my sub infix:<plusplus>($a, $b) { $a + $b + 1 }
    is (try EVAL '1 plusplus 2'), 4, 'an operator in try EVAL';
}

sub maker() {
    my sub postcircumfix:<⟦ ⟧>($a, $b) { "$a at $b" }
    -> $i { 'x'⟦$i⟧ }
}
is maker()(3), 'x at 3', 'a postcircumfix in a returned closure';

{
    my sub if() { 5 }
    my @seen;
    @seen.push(if);
    @seen.push: if;
    is-deeply @seen, [5, 5], 'a routine named like a modifier is called';
}
