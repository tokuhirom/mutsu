# More rows of Rakudo's own tests, fifth part

- A routine with a native return type (`--> int`, `--> str`, `--> num`) unboxes
  an object with an `is box_target` attribute.
- The native integer a `multi` returns widens when it is stored into a `num`.
- A `multi method ACCEPTS(Junction $j)` gets the junction on the left of `~~`
  whole.
- `has ($.a!, $.b?)` marks an attribute of a list as required or optional, and
  `;` separates such attributes.
- `Range.int-bounds` answers a `Failure` for a range without integer bounds.
