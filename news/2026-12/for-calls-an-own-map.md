# A `for` calls the source's own `map` where Rakudo does

- A `for` over an object whose class declares a method `map` calls that method when the value of the loop is used, when the loop has a `FIRST`, `NEXT` or `LAST` phaser, or when its block takes an optional, slurpy or capture parameter. The method gets the block and, for a labelled loop, the label. Any other loop walks the object's iterator, as before.
- The call is compiled into loops of a file that declares such a method; other programs are compiled as before.
- `callsame` from a class's own `map`, `grep`, `sort`, `head` or `sum` into the built-in one reads the class's `iterator` or `list`, where it took the object as one item.

(#25109)
