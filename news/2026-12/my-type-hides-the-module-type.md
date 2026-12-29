# A block's `my` type leaves the module's type alone

A `my class` in a block of a module was mixed up with the module's own class of
the same name:

```raku
module MM {
    class K { method o { 'outer' } }
    {
        my class K { method o { 'inner' } }
        my K $k .= new;         # died: expected MM::K but got MM::K
        say $k.o;               # inner
    }
    for ^1 {
        my class K { method o { 'loop' } }
        say K.o;                # loop; it was outer
    }
}
```

In a `unit module`, `MM::K` in the block was the block's class, and a typed
attribute of a class of the module was checked against it.

`K` is the block's class now, and `MM::K` the module's: in a variable, a
parameter, a return type, an attribute and a parent class, in a loop body, and
for a `my role`, a `my enum` and a `my subset`, too.
