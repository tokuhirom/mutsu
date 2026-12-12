# A caught exception's `.message` is an ordinary method call again

ADR-21132 slice 2 (G2, first half). The message computed at a `.throw` was stamped onto the
exception as a hidden attribute, and four copies of a by-name check (`CallMethod`,
`CallMethodMut` and two in the instance slow path) answered any later `.message` call from it.
So `$!.message = "b"` on an `is rw` message attribute after the throw was invisible: `.message`
still said the old text. The cache is now read only by the renderer
(`Interpreter::exception_message_text`), and the four copies are gone. Part of #11276.
