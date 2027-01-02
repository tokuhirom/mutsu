# Code in the pattern of `s///` changes outer variables

`sub f { $s ~~ s/x { $n++ }/y/ }` left the `$n` outside the sub as it was, and
gave its value to a `$n` of the caller. The code now changes the variable that it
names, in a sub, a closure, a `.map` block or a `start`, as the code in `m//` did.
