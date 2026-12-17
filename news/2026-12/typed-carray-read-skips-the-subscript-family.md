# Reading a typed `CArray` element no longer runs NativeCall's subscript routines

`$c[$i]` on a `CArray[num64]` (or any `CArray` of a native integer or
number type) went through the `postcircumfix:<[ ]>` family that `use
NativeCall` imports, which calls the array's `AT-POS` multi, which answers a
native reference to the element. Each read cost about 80,000 instructions.

When the subscript resolves that family from the NativeCall source mutsu
pins, the index is an `Int`, and the array's class takes its `AT-POS` only
from one of the typed roles of the pinned `NativeCall/Types.rakumod`, the VM
now answers the same native reference directly (ADR-22471 D2). Measured with
callgrind on a loop of `$c[1]` reads: 80,000 to 15,000 instructions per read. A list or
`WhateverCode` index, a subclass with its own `AT-POS`, or a user
`postcircumfix:<[ ]>` in scope still take the routines.
`MUTSU_NATIVECALL_INTRINSICS=0` turns it off.
