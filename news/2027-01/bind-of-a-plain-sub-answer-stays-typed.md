# JSON::Fast decodes at its earlier speed again

A sub that binds the answer of another sub handed one of its variables
(`my $key := parse-string($text, $pos)`) left the typed engine since #25786,
because the answer may be the variable itself. That is so only for a sub that is
`is rw` or `is raw`, or uses `return-rw`. The compiler now looks at the
declaration, also when it comes further down, and keeps the caller in the typed
engine when the callee answers a value.

`from-json` had become 2.9 times as expensive in instructions; it is back to
what it was.

A write to a variable bound to a value (`my $r := chars("abc"); $r = 2`) inside
such a sub changed the variable. It dies now, as in Rakudo.
