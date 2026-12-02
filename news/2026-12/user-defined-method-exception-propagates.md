# An exception from a user's `.defined` is no longer swallowed

`*.defined`, `!*.defined`, `with`, `andthen` and their kin ask for
definedness through one VM op. When the value's class declares its own
`defined` method, that op calls it. If the method threw, the op silently
answered the built-in definedness instead (#19945). The enclosing `CATCH`
still saw the exception, but then the block went on after the call instead
of leaving.

EEL's `t/36-presence-index.t` hit this in a `throws-like` whose subtest ran
twice as many tests as it planned. It now passes all 35 tests, as on rakudo.
