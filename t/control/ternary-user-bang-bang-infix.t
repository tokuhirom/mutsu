use Test;

# A user `infix:<!!>` in scope does not claim the `!!` that closes a `??`
# then-branch (rakudo's `$*GOAL` infix stopper, #20455).

plan 6;

class DefinedAlt {
    has $.v;
    method condition-was-defined { $.v.defined }
}
multi sub infix:<!!>(DefinedAlt:D \cont, \b) {
    cont.condition-was-defined ?? cont.v !! b
}

is (1 ?? 2 !! 3), 2, 'a conditional after the declaration: then';
is (0 ?? 2 !! 3), 3, 'a conditional after the declaration: else';
is (DefinedAlt.new(v => 5) !! 9), 5, 'the user operator outside a conditional';
is (DefinedAlt.new !! 9), 9, 'the user operator: undefined condition';
is (False ?? 1 !! DefinedAlt.new(v => 4) !! 0), 4,
    'the user operator inside the else-branch';
is (True ?? (1 ?? 'a' !! 'b') !! 'c'), 'a', 'a nested conditional in the then-branch';
