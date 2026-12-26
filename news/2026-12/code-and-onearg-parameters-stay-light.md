# Blocks with a `&f` parameter and `+@args` signatures are cheaper to call

A block that takes a code parameter (`@basis.map(-> &b { b(|@a) })`) and a sub or
block with a `+@args` or, held in a variable of the program, a `*@args` parameter
no longer need the full call frame. Two kinds of wrong answers went with it: `.map` and
`.grep` now refuse a value that is no code for a `&f` parameter, and `Nil`
arguments of a `+@r` and a `**@r` are stored as `Any`, as in Rakudo.
