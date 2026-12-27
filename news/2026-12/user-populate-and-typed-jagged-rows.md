# `POPULATE` builds the object, and rows of typed arrays with an open dimension

`Mu.bless` allocates the object and calls its `POPULATE` with the named
arguments as one hash; what that answers is what `.new` answers. A class (or a
role it does) that declares a `POPULATE` now gets that call. mutsu built the
object first and called the method afterwards, with the constructor's own
arguments, or not at all.

- The native build is `Mu.POPULATE`, reached by `callsame`, `callwith` or
  `self.Mu::POPULATE(%h)`. It fills the object that was allocated, and an
  attribute the method has set already keeps its value unless an argument names
  it.
- A subclass has a `POPULATE` of its own, so it does not inherit one that the
  user wrote, and `BUILDALL` is no longer called by a constructor, both as in
  Rakudo 2026.11.
- `$obj.POPULATE({x => 4})` works on an object made with `CREATE`.

The rows of a typed array with an open dimension are arrays of its type: `my int
@a[2;*]` has rows of `array[int]`, a slot nobody wrote is `0` (`Int` for `my Int
@a[2;*]`), a whole row can be assigned, and `.raku` shows the shape.
