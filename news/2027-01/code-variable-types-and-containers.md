# Types, defaults and containers of `&` variables and attributes

- `my (Int &f)` and `my (&f of Int)` declare a `Callable[Int]`, as `my Int &f`
  does. The elements of a declared list may have an `of` trait
  (`my ($x of Int, $y) = 1, 2`).
- `my Int &c is default(…)` starts as its default, and a `Nil` stored through
  another name of a `&` variable resets it to the default.
- `f(&!cb)` hands a raw or rw parameter the attribute's container.
- `<a b> X=> $v` and `<a b> Z=> $v` make pairs that hold the container of `$v`.
- `@a[5; -1]:delete` answers `Nil` when there is no row to delete from.
