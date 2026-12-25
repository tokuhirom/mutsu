# `*@x` keeps bare values bare however the routine is called

When no argument has a container, the elements of a `*@x` are the values
themselves, and writing to them is refused. That was only noticed for arguments
written as literals in a direct call. It now also holds for a routine called as
a value or as a method object, a routine given to `.map`, and for arguments
that are a constant, a type or enum value, the result of a routine, or the `$_`
of a loop over values.
