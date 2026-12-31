# Binding array elements in a loop is faster

A statement such as

```raku
$dispatch[$_] := &handler for 0x20..0x7E;
```

packed the bound value and the name of its source into a temporary pair, which
the store took apart again. In a compiled loop the value now goes straight into
the element. Terminal::ANSIParser fills its dispatch tables this way each time a
parser is made.
