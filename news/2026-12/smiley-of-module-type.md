# `Foo:D` of a type declared in a module

In a module, `Bar ~~ Bar:D` for a `Bar` declared there was `True` for the type
object too, and so were `when Bar:D` and `.grep(Bar:D)` (#24543). `Bar:D` and
`Bar:U` are types of their own again:

```raku
module Q { class Bar { }; say Bar ~~ Bar:D }   # False, was True
```

Matching against a class declared in a `my package` no longer overflows the
stack.
