# A loop that writes the items of `.squish` compares what it left

`.++ for @a.squish` compared all elements before the loop ran. It now compares
an element when the loop asks for it, as Rakudo does, so `2, 2, 3` becomes
`3, 3, 3` and not `3, 2, 4`. The same holds for `.unique(:with(...))` and
`.repeated(:with(...))`, and for `.squish` behind `.map`, `.skip` and the like.

Other writes to the items of a list (#23183):

- `.++ for unique(@a, :with(&[==]))` and `.++ for @a.map({ $_ }).nodemap({ $_ })`
  write the array instead of dying.
- `@a.sort(-*)[0] = 5` writes a copy, as the loop `.++ for @a.sort(-*)` does,
  instead of dying.
- `(gather { take 1 })[0] = 5` is refused with "Cannot modify an immutable
  Int (1)". The store was dropped without an error.
