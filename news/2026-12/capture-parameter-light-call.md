# A sub that takes `|c` uses the short call

`sub f(|c)` ran the general argument binder on every call. The arguments left
over are now packed into the Capture before the short bind, each by the rule a
`\x` parameter binds it with, so a forwarded `|c` still writes the caller's
variables. A call with a named argument keeps the general binder.

Assigning to the capture parameter itself (`c = 5`) now always dies, as in
Rakudo; with a named argument, or in a method, it was accepted.
