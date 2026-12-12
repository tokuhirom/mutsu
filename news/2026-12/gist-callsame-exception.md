# `callsame` from a user `gist` reaches `Exception.gist`

A user `method gist` that defers with `callsame` has the next `gist` in the MRO as its next candidate. For an Exception subclass that is `Exception.gist`, which renders the message. The deferral frame always bridged `gist` to `Mu`'s base, so mutsu printed `E.new(...)` instead. A built-in class between the user's classes and `Any` that declares the method now comes before `Mu`'s base.

`X::Protocol::HTTP` declares `method gist { return callsame unless $.origin; ... }` on `class X::Protocol is X::Protocol::Internal is Exception`. Its `t/http.t` now passes, as on rakudo (#21255).
