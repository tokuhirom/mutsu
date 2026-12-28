# A clone shares an empty attribute after a private read

Reading `@!a.elems` or `%!a.elems` in a method now makes a later
`clone` share the empty container with its original. A read in a
branch that never runs leaves the container untouched (#24051).
