# `$x := $i` with a native `$i` takes the fused bind

`BindLocalScalar` (ADR-9291 D3) now also fuses a bind whose source is a
native `int` / `num` / `str` local (#22399). The first bind still runs the
general store, which gives the native slot a cell carrying its constraint
(PR 22810); every later bind seats that cell in the target slot directly. A
loop rebinding `$x := $i` each iteration went from about 14,100 to 2,300
instructions per iteration (release, callgrind slope).
