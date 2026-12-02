use Test;

# #19950: `&name.candidates` of a multi family a block-scoped `use` bound
# (ADR-8751 stage 2) lists the imported candidates, not the registry's
# candidates of the name: the import hides the enclosing family, in
# introspection as in dispatch.
plan 6;

use lib 't/lib';

multi sub uibo-g(Num $a) { "outer-num" }

is &uibo-g.candidates.elems, 1, 'the outer family has its own candidate';
{
    use UseInBlockOwnMulti;
    my @sigs = &uibo-g.candidates».signature».raku;
    is @sigs, [':(Int $a)'], 'a block-imported family lists only its candidates';
    is &uibo-g.candidates[0](3), 'imported-int', 'and they are callable';
    my $n = 1e0;
    is (try uibo-g($n)) // 'hidden', 'hidden', 'as dispatch hides the outer family';
}
is &uibo-g.candidates».signature».raku, [':(Num $a)'], 'the outer family is back after the block';
{
    use UseInBlockUserOperators;
    is &infix:<+/+>.candidates.elems, 2, 'an imported user operator family too';
}
