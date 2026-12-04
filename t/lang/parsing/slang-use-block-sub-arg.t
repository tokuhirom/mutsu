use v6.e.PREVIEW;
use lib 't/lib';
use Test;

# A `&sub` a block declares, passed to a slang's `use` in that block, reaches
# the slang at parse time (#20289, overload::constant's own suite). Two blocks
# may each declare a handler of the same name: each `use` gets its own.

plan 4;

{
    sub integer { "a$^a" }
    use OverloadConstantLike &integer;
    is 42, 'a42', 'the block\'s handler runs on the literal';
}

{
    sub integer { "b$^a" }
    use OverloadConstantLike &integer;
    is 42, 'b42', 'a later block\'s handler of the same name is its own';
}

{
    sub integer { $^a; 21 }
    use OverloadConstantLike &integer;
    ok 42 == 21, 'a handler may return a number';
}

is 42, 42, 'outside the blocks: untouched';
