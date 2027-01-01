# `@!a[0..1]` in a hot method

A slice of an ordinary Array by a range of Ints made a hot method leave its
specialized body on every call. The body now makes the List of the elements'
containers itself.
