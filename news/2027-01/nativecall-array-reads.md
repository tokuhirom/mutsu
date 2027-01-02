# Faster array code in files that use NativeCall

- Array reads in a file that says `use NativeCall` no longer leave the
  compiled body of a hot sub or method: NativeCall's `[ ]` candidates take a
  `CArray` only.
- Loops over a range that read `$_` (`$array[$_] = @items[$_] for ^@items.elems`)
  and `CArray[$type].new` now run in compiled bodies as well.
