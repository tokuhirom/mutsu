# A `TWEAK` that calls `max` or `min` runs without a frame again

`submethod TWEAK() { $!depth = 1 + max($!left.depth, $!right.depth) }` computes
its attributes without setting up a method frame. Since attribute accessors are
passed on as containers when they are arguments, such a body had fallen back to
a full frame. Constructing a heap node of that kind is about twice as fast.
