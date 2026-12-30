# `succeed` reaches the block with a `when`, and `last` takes its arguments as a list operator

A `succeed` ends the innermost block that holds a `when` or a `default`, also
when a routine called from that block runs it, or when the block is the body of
a routine, a `do for` or a `.map`. It used to end only a clause it was written
in, and died with "succeed without when clause" elsewhere. A block with a
`when` that is left while its `gather` waits no longer starts over (#25675).

`last`, `next` and `redo` read what follows as any list operator does:
`last Empty`, `last Nil`, `last (1, 2)`, `last { ... }` and `last :a` are calls
with that argument, refused in Rakudo's words, and no longer loops that end in
silence or syntax errors. A name in capitals is still a label, unless it is a
type or a constant.
