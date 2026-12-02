# A failed single-character match formats nothing

The parser's `parse_char` matches one expected character, such as `'('`,
`';'` or `'{'`. When the character is not there, it reports a parse error
that describes what was expected as `'x'`. The parser backtracks, so most of
these failures happen on a parse that succeeds: about 190 for the 66-line
`bench-threads-serial`. Each one ran `format!` to build that description and
then threw it away.

A printable ASCII character -- nearly every one the grammar asks for -- now
borrows its description from a table built at compile time (`quoted_char`).
The text is byte-identical, which a unit test pins against `format!`. The
outer-redeclaration check, which keys every declaration and reference by
sigil and name, also builds the key without `format!`.

On `bench-threads-serial` the parse goes from 2.81M to 2.70M instructions
(-3.9%).
