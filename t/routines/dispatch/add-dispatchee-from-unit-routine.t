use Test;
use lib 't/lib';
use nqp;

# A unit-level routine that adds a candidate to a block's multi family keeps
# the block's own candidates and the new one (#23079).

plan 7;

sub push-multi(Routine:D $target, $code) { $target.add_dispatchee(nqp::decont($code)); Nil }

{
    multi ffoo('one') { 'one' }
    multi ffoo('two') { 'two' }
    push-multi(&ffoo, sub ('three') { 'three' });
    is ffoo('one'), 'one', "the block's first candidate stays";
    is ffoo('two'), 'two', "the block's second candidate stays";
    is ffoo('three'), 'three', 'the added candidate is tried';
    is &ffoo.candidates.elems, 3, 'the family has three candidates';
}

{
    use FileImport::MultiFoo;
    is ffoo('one'), 'imported one', 'a later block has its own import';
    is &ffoo.candidates.elems, 2, 'with its own candidates only';
    dies-ok { ffoo('three') }, "and not the other block's added one";
}
