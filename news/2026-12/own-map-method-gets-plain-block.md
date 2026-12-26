# An object's own `.map` gets the value of its block

`my $r = $x.map({ .<a><b> })` keeps the containers of the elements when `$x` is a
list, which mutsu does by rewriting the block to answer a one-item list. It did so
for an object with a `.map` method of its own too, and that method saw the list.
The block is now rewritten only for a list. This was a regression since v2.0.0 and
broke a test of `Red` (#24548).
