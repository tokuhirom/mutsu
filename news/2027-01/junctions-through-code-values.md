# A Junction threads a call through a code value

- `code($j)`, `$code($j)`, `$j.&code` and `.map(&f)` of a named routine whose parameter does not take a Junction run it once per eigenstate, as `f($j)` does.
- A Junction that stands in an array element, a hash value or a `$` variable threads too; such a call died with a type check error.
- The first eigenstate reaches a sigilless or `is raw` parameter. It read the Junction of the caller's variable before.
- Of several Junctions, an `all` or `none` is threaded before an `any` or `one`, through a code value as by name.
- `f($j)` of a routine with `.wrap` runs the wrapper.
