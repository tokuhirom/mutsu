# A method that returns `C.new(k => ...)` runs without a frame

A method whose body ends in a named-argument construction, such as
`method shift($d) { Point.new(x => $.x + $d, y => $.y - $d) }`, now runs as a
method kernel. The kernel evaluates the arguments and builds the object with
the construction site's own direct lane, under the same memo checks the
generic `.new` makes, so a class whose construction runs user code (TWEAK,
BUILD, typed attributes) still takes the ordinary path.

Such a method used to need the full lean frame because the class name is
read by name. On the Raku++ `objects-steady` kernel (#22468) a
`$p.shift(1)` call went from about 15,500 to 6,300 instructions, and one
iteration of the benchmark loop from about 24,200 to 15,100.
