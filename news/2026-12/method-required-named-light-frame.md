# A method's required named parameter binds on the light frame

A method with a required named parameter (`:$a!`, `Int :$a!`), multi candidates included, used to
send every call to the general binder, even one that supplied the key. The lean method frame now
admits such a parameter. Each call still checks that the key is present, so a call that omits it
takes the general binder and raises "Required named parameter 'a' not passed" as before. A typed
one is checked through the same precomputed plan as an optional typed named parameter.

On a profiling build (callgrind slope per call), `$c.o(1, :a(2))` with `:$a!` went from 18.0k to
11.2k instructions, and with `Int :$a!` from 33.1k to 11.4k (#22727).
