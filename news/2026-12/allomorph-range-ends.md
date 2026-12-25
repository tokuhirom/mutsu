# A range keeps the allomorphs it was written with

`<1> .. <10>` kept the numbers of its ends only. `.raku`, `.gist`, `.min`,
`.max` and `.bounds` now answer the `IntStr`s, as in Rakudo, while the elements
stay the plain numbers. `Range.new(<1>, <3>)` kept the allomorphs but counted as
a single element; it is the same range now (#23962).
