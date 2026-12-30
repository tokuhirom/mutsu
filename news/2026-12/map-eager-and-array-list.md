# `.map({ $_ }).eager` and `@a.List` are faster

`.eager` and `.List` on an unread `.map`, `.map` on an array read through its
elements' containers, and `.List` on an array no longer go through the general
method call. A `.map` whose block only computes a value reads the array's
containers in one go instead of one at a time (#24358).
