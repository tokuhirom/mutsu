# A nested `BEGIN` reaching a class-typed array or hash runs at parse time

A `BEGIN` in a block or a routine that reaches an array or hash typed by a
class the parse composed (`sub f { my class K { }; my K @a; BEGIN @a.push(K.new) }`,
or a unit class) now runs when the parser reaches it (ADR-20414). It starts
from the typed container, which checks its elements as the variable does.
Scalars typed by such a class already ran this way.
