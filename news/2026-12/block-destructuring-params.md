# Blocks that take their argument apart run faster in `.map`, `.grep` and `.sort`

`@pairs.map(-> ($a, $b) { ... })` no longer builds a full call frame per
element, and neither do nested patterns (`-> ($a, ($b, $c))`) and patterns with
an array or hash part (`-> ($a, @b)`), in a loop or called by hand.
