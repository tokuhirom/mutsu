# A stash subscript `Pkg::{ ... }` takes a semilist

`OUR::{ ... }` and `Pkg::{ ... }` parsed their subscript as a single
expression, so a statement modifier inside it (`OUR::{ S/^tb-// given $k } =
...`) died with "Confused". The subscript is now parsed like any hash
subscript's semilist. This lets Termbox load (#20846).
