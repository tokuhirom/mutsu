# An ASCII identifier skips NFC normalization

Raku normalizes identifiers to NFC, so `café` written with a combining
accent and `café` written precomposed name the same variable. The parser
did this by running every identifier it read through the NFC decomposition
and recomposition iterators: 382 times for the 66-line `bench-threads-serial`,
about 250 instructions each, though nearly every one was plain ASCII.

ASCII text is already in NFC: no ASCII character decomposes or composes
with another. `normalize_raku_identifier` now copies an ASCII name as it is,
and runs NFC only for a name with a non-ASCII character. A unit test pins
the result to `nfc()` for ASCII names and for decomposed, precomposed, Hangul
and Angstrom-sign names.

On `bench-threads-serial` the parse goes from 2.73M to 2.61M instructions
(-4.4%), now just under 1,000 per source byte.
