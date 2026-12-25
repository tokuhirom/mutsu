# A sub of a module body reads the module's variable, not its caller's (#23667)

```raku
module M {
    my $q = 3;
    sub f { $q }
    { my $q = 5; say f() }        # 3, was 5
    for 7 -> $q { say f() }       # 3, was 7
}
```

The subs of a `module`, `package` or `class` body find the body's variables in
the package store, which was filled when the body ended. A call made while the
body still ran found the variable by name instead, and so saw the calling
block's own variable of the same name, and wrote to it.

A statement of the body that declares such a name again now has the body's
variables in the store while it runs (`OpCode::ShadowedBodySlots`, the slot form
of what a class body already did). A `$q++` in the block itself steps the
block's variable, whatever the store holds.
