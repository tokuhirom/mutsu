# A missing module is a compile-time error wherever it is named

`say 1; if 0 { use Nope }` and `say 1; sub f { need Nope }` ran and failed only
when control reached the statement. The unit is now refused before it runs, as
in rakudo. If a `BEGIN` or a computed `use lib` may still change where modules
are searched, the error comes when the statement is reached, as before.
