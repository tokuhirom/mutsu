# `pop`, `shift`, `push` and their family judge their first argument as rakudo does

`pop (1, 2)` went on as if an element had been taken, and `pop 3` said that an
empty Array could not be popped (#24121). The subs now bind their first argument
like rakudo's `@` parameter does:

```raku
pop (1, 2);          # Cannot call 'pop' on an immutable 'List'
pop %h;              # Cannot resolve caller pop(Hash:D); ...
pop 3;               # refused while the program is compiled
push (1 ... 3), 4;   # Cannot resolve caller push(Seq:D: Int:D); ...
pop Buf.new(1, 2);   # 2; it was "Cannot pop from an empty Array"
```

A Range or a Set in `$_` is also a list where `$_` has no container of its own
(#23782):

```raku
for 1..3, 9 { my @b = $_; say @b.elems }   # 3, 1; it was 1, 1
say map({ [$_] }, 1..3, 9);                # ([1 2 3] [9])
```

With this, every one of the 2,658 calls in the comparison of built-in arguments
with rakudo agrees, apart from the two accepted differences.
