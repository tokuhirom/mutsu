# Element subscripts mean the element in more places

- `$obj.attr[0, 1]:delete`, `$obj.attr<a b>:delete` and `$obj.attr[*-1]:delete`
  remove the elements they name. They removed another element or nothing.
- `given a[0]`, `for a[0, 1]` and `temp a[0]` write to the elements of a
  sigilless variable, and the same forms work on what a routine returns
  (`f()[0]`) and inside parentheses. The topic of a slice is read-only.
- `{ $_ = 9 }(%h<z><y>)` and `$block(%h<z><y>)` create the missing element.
- An array of a set size (`my @a[3]`) no longer grows by a `push` through a
  bound name or from a thread, nor by an element outside it that is passed to
  an `is rw` parameter.
- `int @x` refuses an `Array[Int]`, as a parameter, in multi dispatch and as a
  bind. `Array[Int]` is no `Positional[int]`.
