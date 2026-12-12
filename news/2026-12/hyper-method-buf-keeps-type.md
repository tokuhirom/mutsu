# A hyper method call over a Buf keeps the Buf

`Buf.new(1,2)».succ` answered the List `(2 3)`; rakudo answers
`Buf:0x<02 03>`. A hyper method call or `».&code` over a `Buf`/`Blob` now
rebuilds the receiver's own type when every result is storable. A `Bool`
stores as its `Int`, and an out-of-range `Int` wraps. When any result is not
storable (`».Str`, `».Num`), the result is a `List`, as rakudo answers when
its `.new` fails. A nodal method (`».elems`) still gives a `List` (#21517).
The prefix/infix hyper operators and `deepmap`/`nodemap` are #21538.
