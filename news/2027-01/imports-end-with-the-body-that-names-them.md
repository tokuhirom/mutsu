# Imports of a module body end with it, and primed routines check what they return

- A constant that a `use` inside the body of a module or class imports no longer
  changes what `NAME[..]` means after the body, when the file has a constant of
  that name too.
- The signatures of the subs and methods of such a body can name what it imports:
  `module M { use NativeCall; our sub f(--> CArray) { … } }` and, in general,
  parameters and return types written with an imported constant.
- A routine made with `.assuming` whose arguments are all assumed checks the
  return type of its routine again (`&f.assuming(5)()`), and so does one that
  got a `Pair` in front of a parameter with a `where` clause.
