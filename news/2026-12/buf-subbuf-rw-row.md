# `Buf.subbuf-rw` writes through on every call route

`$b.subbuf-rw(...)` answered a write-through `Proxy` only when `$b` was a
variable; on an array element or any other receiver it answered a copy, so
`my $r := @a[0].subbuf-rw(0, 1); $r = Buf.new(8)` died "Cannot assign to an
immutable value". The `Buf.subbuf-rw` rows now answer the proxy themselves,
and the VM's name check for it is gone (ADR-11276 §9.257).
