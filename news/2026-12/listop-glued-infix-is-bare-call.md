# A listop name with a glued operator is a bare call

`callsame~'>'`, `join~"b"` and the other built-in listop names now read an
operator glued to the name (no whitespace) as infix on the bare call, as
rakudo does: its listop arguments need whitespace first. mutsu took the
operator as a prefix on an argument, so `'<' ~ callsame~'>'` dropped the
closing text.

Method::Modifiers' `around` wrapper (`{ '<chars>'~callsame~'</chars>' }`)
now answers like raku (#21105).
