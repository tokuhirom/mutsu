# Required named array and hash parameters bind on the fast path

A method with a required plain aggregate named parameter (`:@point!`,
`:%opts!`) used to fall back to the general binder on every call, even
though the optional form (`:@point`) already bound the supplied container
directly. The fast path now admits the required form too: it binds only
when the call supplies the key, so a call that omits it still reaches the
general binder and dies with the usual error.

A call like `$t.m(:@point, :$jacobian)` to such a method (plain or multi)
went from about 42.7k to 10.1k instructions (#22727).
