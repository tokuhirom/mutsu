# Calling a `multi` through its value

`@a.map(&p)`, `@a.reduce(&p)` and a call of a `&f` parameter that holds a
`multi` run the winner a direct call `p(...)` would, without gathering and
ranking the family's candidates for every element.
