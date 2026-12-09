# A raw slurpy element relayed as an argument keeps the caller's container

When a `*@a is raw` slurpy element was passed on to a routine that binds a container, mutsu passed the element's value instead of its container. The routine might be another raw slurpy, an `is rw` parameter or a sigilless parameter (`sub r0(*@a is raw) { r1(@a[0]) }`). The relayed write was then lost, or `is rw` died with "expects a writable container":

```raku
sub r1(*@a is raw) { @a[0]++ }
sub r0(*@a is raw) { r1(@a[0]) }
my $x = 1; r0($x); say $x;   # rakudo: 2; mutsu was 1
```

A raw slurpy is a `List` whose items are the caller's containers. The argument-position subscript (`IndexArgRef`) handed out element locations only for a mutable `Array`. It now also hands over a `List` item that already *is* a container. Nothing is promoted, so a `List` value item still declines, just as `(1, 2)[0]` passed to `is rw` still dies. Fixes #20772. This is part of ADR-19693 stage 4: an element argument binds its element container.
