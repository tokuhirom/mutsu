# A control exception in a `CONTROL` block has its backtrace

`.backtrace` of the exception a `CONTROL` block is given was `Nil`. A warning,
`take` or `emit` now has the frames of the place that raised it, and `.gist`
shows them. The message of the others is rakudo's (`<next control exception>`),
the `CX::*` classes do `X::Control`, so `when X::Control` matches them, and
`.throw` inside the handler no longer runs the handler again (#24273).
