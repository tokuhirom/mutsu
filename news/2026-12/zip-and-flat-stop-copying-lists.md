# `Z` and `.flat` stop copying lists they only look at

`@a Z @b` copied each operand several times before it built a row: twice to see whether the list ends in `*`, once to
wrap an Array's element containers, once to read them back and once more into the rows. The check now looks at the
last element, and a column's elements move into the rows.

`.flat` first looks for a deferred `.map` / `.grep` below the list it flattens. That walk copied every row and recorded
every element container in a hash set, also when the row held only numbers and strings. It now skips an element
container that holds a scalar, and records the few containers it does visit without allocating.

Both were found in the line that builds the expressions of Anton's Brute-force benchmark (#23292, #23293, #21074).
