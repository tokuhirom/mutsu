# The `CX::*` classes are declared like the other built-in exceptions

`CX::Warn.new(message => "q").raku` shows the message, a subclass of
`CX::Warn` takes a `message`, and `.^roles` lists `X::Control`. A `CONTROL`
handler given a `proceed`, `succeed` or `done` sees the frames of the place
that raised it, although they have ended (#24279).
