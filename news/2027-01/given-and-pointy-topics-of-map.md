# A `.map` topic handed on by `given`, or declared as `-> $_`

- A sub with a raw parameter that writes it below a `given` or `with`, or in the
  default of another parameter, writes the element that a `.map` or `.grep`
  block gives it: `sub st(\x) { .++ given x }; @a.map({ st($_) })`. It died with
  "Cannot modify an immutable Int".
- The topic that a block declares as its parameter is read-only:
  `@a.map(-> $_ { $_++ })` dies, as it does for `-> $x { $x++ }`, and a routine
  given that `$_` cannot write the element. It changed the array.
