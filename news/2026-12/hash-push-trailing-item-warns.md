# `Hash.push` warns on a trailing item

`Hash.push` and `Hash.append` now drop a key that has no value. They raise
rakudo's resumable `Trailing item in Hash.push` warning, which names a typed
hash's type (`Hash[Int].push`, `Hash[Any,Any].push`). Before this change,
`%h.push: "b"` silently stored `b => Nil` (#21718).
