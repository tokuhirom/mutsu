# An exception is its message in every string context

`$! ~ "x"`, `$e x 2`, `%h{$e}`, `$e ~~ /…/`, `$e cmp "…"` and a `Str()` coercion
took an exception of a class with a `method message` for `E<19>`. They take its
message now, as `.Str` and `"$e"` did.

An exception given to `fail` or `Channel.fail` stays what it is: calling a
method on the Failure, or receiving from the Channel, threw an `X::AdHoc` when
the class was not named `X::…`, so `CATCH { when MyError { … } }` missed it.
`Promise.break` with an object that is no exception makes it the payload of an
`X::AdHoc`.
