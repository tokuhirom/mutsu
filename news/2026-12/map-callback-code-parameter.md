# A closure made in a `.map` callback keeps the callback's `&` parameter

`({ 5 },).map(-> &foo { (1, 2).map({ foo() }) })` died with "Unknown function:
foo" when the inner list was read after the callback had returned. A closure
that leaves a `.map`, `.grep` or `.first` callback now holds the code value it
was given.
