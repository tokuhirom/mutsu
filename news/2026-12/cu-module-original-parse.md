# A module's `$*CU` comes from its own parse

A module file's compile-time `$*CU` is now converted from the parser tree its
own load produced, as the main program's already was, instead of parsing the
module's source a second time and replaying its slangs. A module's CHECK phaser
that reads or rewrites `$*CU` works the same, and its load no longer pays for a
second parse (ADR-17558 §7.23, #17558).
