# A malformed `\c`, `\x` or `\o` is a compile-time error

`"\c[no such name]"` was an empty string, and `"\c[LF, no such name]"`, `"\c[]"`
and `"\c!"` were accepted too. They are now refused with Rakudo's message
(`Unrecognized character name [no such name]`), in every quoting construct, in
the halves of `s///` and `tr///`, and in regexes. Quotes and regexes read these
escapes with the same code, so a regex takes `\cA`, `\c?`, `\c[1_0]` and a
negated list (`\C[CR,LF]`) as well.

The report about deprecated code ends with Rakudo's request to contact the
author, `.perl` is reported as deprecated, and `RAKUDO_NO_DEPRECATIONS` turns
the report off. `&say.raku` is the proto Rakudo shows, `proto sub say (|) {*}`
(#24015).
