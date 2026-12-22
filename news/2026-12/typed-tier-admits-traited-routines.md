# Exported and other traited subs run on the typed tier

A sub declared with a trait (`is export`, `is pure`, `returns Int`, ...) never got a typed body
(TRIR). The parser's record of the written traits stands as the first statement of the body, and the
typed tier declined the whole routine for it, so no exported sub of any module had one.

The record is skipped now, and a call through an imported name (or a `&code` variable) tries the typed
body before the light bind. The body runs in its own compilation unit, so a module's private helpers
and operators still win over the program's. `is DEPRECATED` routines keep the general path, and
`is hidden-from-backtrace` is carried to the typed body.

A by-name call out of a typed body also sees two callees it used to miss: a routine whose registration
a warm precompiled run had deferred, and a `multi` candidate that joins a core routine's family
(`multi await(Fut $f)`), which the built-in used to win over.
