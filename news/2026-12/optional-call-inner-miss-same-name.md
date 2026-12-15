# `.?` no longer swallows a same-named miss inside the method it found

`class C { method close { Any.close } }; C.new.?close` printed `Nil`. The
`.?` call took the inner `Any.close` miss for its own receiver's, because the
miss names the method `.?` called and `C.new ~~ Any` holds. Rakudo dies with
`No such method 'close' for invocant of type 'Any'`.

A miss that names another type than the receiver's own class, while that
class declares the method, now propagates: the receiver's lookup found the
method, so the miss came from inside its body (#22258). A receiver's own miss,
including one dispatched under a core parent's name (`class E is Array`),
still answers `Nil`.
