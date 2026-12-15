# A lexical class spelled like a core type constrains `my` declarations

`{ my class Int { }; my Int $x; $x = 5 }` stored the 5: the declaration's
constraint was the spelling `Int`, and the run-time lexical type lookup leaves
core spellings alone, so the store checked against the core Int. Rakudo dies
with `X::TypeCheck::Assignment`, because 5 is not the lexical class.

The compiler now resolves a `my` constraint whose spelling is a core type's to
the lexical class it names when one is declared in the scopes around the
declaration (keeping a `:D`/`:U` smiley), so the check, the default and every
later store use that class. Outside the declaring scope `Int` is the core type
again (#22286).
