# `given`/`with` with a copy, native or destructuring parameter keeps the outer `$_`

Inside `given EXPR -> PARAM { ... }` the block's `$_` stays the enclosing
topic; only the parameter sees the new value. mutsu got that right for a plain
parameter, but not for three shapes (#22100):

- `-> $x is copy` and `-> ($a, $b)`: the parameter's binding is a one-statement
  sequence whose declaration carries the "restore the outer topic" mark. The
  phaser reordering pass flattened that sequence into the body, so the
  compiler no longer found the mark at the head of the body and left `$_` at
  the new topic. The pass now keeps such a sequence intact.
- `-> int $x` (and any typed scalar parameter that autothreads a Junction):
  the block is called with the topic, and the call ran while `$_` was the new
  topic. The topic is now read into a hidden lexical by a marked declaration,
  so the outer `$_` is restored before the call.
