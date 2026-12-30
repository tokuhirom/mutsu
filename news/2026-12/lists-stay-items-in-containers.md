# Lists stay one item in the containers that hold them

- `my Array @a; @a[0, 1] = [1, 2], [3]; my @b = @a[0]` gives `@b` one element,
  as `@a[0] = [1, 2]` did. The slice assignment of a typed array stored bare
  lists, which `flat`, `my @b = ...` and the like took apart.
- The value of `is default([1, 2])` is one item too when it is read from an
  element or a variable.
- `my Array @a[2] = [1, 2], [3]` works; it died with "expected Array but got
  Int (1)". `my Hash @a[2, 1]` died without any assignment.
- `.map`, `.grep`, `.sort`, `.flat` and `.join` of `my @a[2] = [1, 2], [3]` see
  its two elements, not the three numbers inside them.
- `my Int(Str) @b = @a, 3` refuses `@a`; it stored the number of its elements.
- `.Array` of `my Int @a[2]` is an `Array[Int]`.
- `my @a = $b.list.Seq` of a `BagHash` keeps its own weights.
