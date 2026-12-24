# `$OUTER::_` is the topic around a `for`, `given` or `map` block

In a block with a topic of its own, `$OUTER::_` and `OUTER::<$_>` gave the
block's own topic or Nil. They now name the topic of the enclosing scope, for
reads and writes (#23695).
