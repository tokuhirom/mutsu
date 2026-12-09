# A `my subset` is made at parse time for a later BEGIN

A plain `my subset` is now made when the parser reaches it, at the program's
top level or in a block or routine, as rakudo makes one when it parses it
(ADR-20414, #20166). A plain one is named and unqualified, unexported, has no
trait, stands outside any package, has a base type that resolves as the
unit's will, and has a closed `where`. It composes under its
declaration-site key (`Name\0<id>`, ADR-0047), as a lexical class does. A
later parse-time `BEGIN` of its scope binds the name to that key, so
`sub f { my subset Big of Int where * > 2; BEGIN say 3 ~~ Big }` runs at
parse time instead of staying in the prologue. A `my subset` the parse does
not make hides an outer subset of its name from such a `BEGIN`.
