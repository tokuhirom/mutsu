# An attribute argument keeps its container

`f(x => $!a)` with a `*%opts` parameter, and `f($.a)` with an `is rw` or `is raw` parameter, now hand over the attribute's container, so a write in the routine reaches the attribute, as in Rakudo. mutsu changed a copy, or died with "expects a writable container" ([#23305](https://github.com/tokuhirom/mutsu/issues/23305)).
