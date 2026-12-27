# A slipped hash passes the containers of its values

`f(|%h)` already let a routine with `|c`, a named `is rw` parameter or `*%o` write to the elements of `%h`. The same now holds for any other expression that gives a hash: `f(|%(:v(1)))`, `f(|{ v => 1 })`, `f(|$obj.options)`, `f(|%h<q>)` (#24902).
