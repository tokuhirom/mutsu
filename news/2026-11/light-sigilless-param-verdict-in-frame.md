# A light-bound sigilless parameter keeps its readonly verdict in the frame

A sigilless parameter (`sub f(\v)`) called on the positional-light path used to record whether
it is readonly as an env key, `__mutsu_sigilless_readonly::\v`. That write was the call's first
by-name env write, so every such call allocated the frame's env overlay only to drop it on
return. JSON::Fast's encoder takes its values this way (`jsonify(\obj)`, `str-escape(\text)`,
the `pretty-*` helpers), and the overlay was ~7% of the blocks `to-json` allocated.

When nothing but the routine's own ops can name the parameter's slot, the light binder now
keeps the verdict in a per-frame record (`LexicalState::light_sigilless_marks`), and the readers
those ops reach (assignment, `++`/`--`/`OP=`, `.VAR`, passing the parameter on) ask the record
first. A readonly parameter passed to a call is a value with no source variable, so an `is rw`
candidate of a multi no longer matches it, as in rakudo (#19455, ADR-17376 amendment).
