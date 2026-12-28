# Body traits run in order with BEGIN

A lexical class in a block can interleave `also is` with `BEGIN` even
when the block never runs. The class header runs first. In a top-level
subroutine, each body trait likewise runs at its own position, and the
header traits run after the body has compiled (#23411).
