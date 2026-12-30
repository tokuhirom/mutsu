# `for @a.map({ ... })` pulls each element for fewer instructions

A `for` loop over a `.map` runs the block once per iteration. After the first
element the block is now called directly, without the setup of the bulk loops.
Two differences from Rakudo went away with it: an element pushed onto the source
array while the loop handles the last one is mapped too, and an iterator whose
block died goes on with the next element.
