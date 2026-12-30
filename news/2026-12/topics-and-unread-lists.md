# Topics, gathers in arrays and lazy lists that Rakudo reads the same way

- `do given @!l[0] { $_ = 3 }` writes the element, as do the elements of `$o.l`, `f()` and `@a[0;1]`. They were refused as immutable.
- A `gather` or an endless `.flat` among the elements of `[…]` is not run until its elements are read.
- `flat $list` keeps the elements of a `gather` or a `.map` in the list.
- `(0, |(1..Inf).grep(…), 9)` is a `List`, which can be read many times.
- Reading a finite lazy array one element at a time no longer copies its source for each element.
