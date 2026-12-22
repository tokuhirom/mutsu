use Test;

# A mainline block's `my subset` shadowing the unit's own `my subset` of the
# same spelling stays the block's: a unit-level routine called from the block,
# and every check after the block, keep the unit's subset (#22076).
plan 6;

my subset Pos of Int where * > 0;
sub f { 5 ~~ Pos }

{
    my subset Pos of Int where * < 0;
    is f(), True, 'a unit routine called from the block sees the unit subset';
    is 5 ~~ Pos, False, 'the block sees its own subset';
    my Pos $v = -1;
    is $v, -1, 'a typed variable in the block uses the block subset';
}

is f(), True, 'the unit routine sees the unit subset after the block';
is 5 ~~ Pos, True, 'the mainline sees the unit subset after the block';

{ my subset S of Int where * > 0; }
{ my subset S of Int where * < 0; is 5 ~~ S, False, 'a sibling block sees its own subset'; }
