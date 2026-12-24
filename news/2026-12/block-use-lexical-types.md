# A block's `use` no longer leaves the module's `my` types behind

A `use` inside a block or routine imports for that scope alone. A type the
module declares with `my` and exports stayed bound after the block, so a
module with `my class Range is export` hid the core `Range` from the rest of
the program:

```raku
{ use Ranges; Range.new }      # the module's class
say (1..2) ~~ Range;           # was False, is True
```

Such a type is now undeclared after the block, as other exports already were.
