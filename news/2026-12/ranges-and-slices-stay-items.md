# A range from `$.x` is a list; a list stored by a slice is one item

- `for $c.x { ... }` runs once per number when the attribute `has $.x` holds
  `1..3`. It ran once, with the whole range. `my @b = $c.x`, `[+] $c.x`,
  `@a[$c.x]` and slurpy arguments had the same fault.
- After `@a[0, 1] = [1, 2], [3]`, `my @b = @a[0]` has one element, as after
  `@a[0] = [1, 2]`. The slice stored bare lists.
- After `@a.push(1..3)` or `@a[1;0] = 1..3`, `my @b` of that element has one
  element too.
