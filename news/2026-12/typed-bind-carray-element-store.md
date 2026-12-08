# An element store into a typed `:=`-bound CArray in a routine lands

Inside a routine, `my CArray[uint8] $a := CArray[uint8].new(5); $a[0] = 6`
used to lose the array: the store never reached the instance's
`ASSIGN-POS`, and afterwards `$a` held the type object.

The typed bind stores the instance in the variable's slot, but the frame's
env entry still held the declaration's type object. The element store
resolved its target by name from that entry, and its write-back copied the
type object into the slot. The store now first refreshes a stale frame entry
from the slot, which is the local's authority (#20426). Numeric::Pack's
`t/01-basic.t` now passes 53/53, as on rakudo.
