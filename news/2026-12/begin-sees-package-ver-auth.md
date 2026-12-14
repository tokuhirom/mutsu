# A BEGIN sees a class's `:ver` / `:auth` / `:api`

`class C:ver<1.2> { }; BEGIN say C.^ver` printed `(Mu)` (#22101), and so did
an `INIT` phaser. The header's adverbs were set by `__MUTSU_SET_META__`
statements that run with the unit, while a purely declarative class is
composed when the parser closes it (ADR-19959) and a parse-time `BEGIN` reads
that composed class.

When the parse composes a package declared with a header, it now records the
header's literal adverbs as the package's metadata right away, as rakudo sets
them at the declaration. A lexical class also gets them under its
declaration-site key, which a parse-time `BEGIN` resolves its name to. The
unit's own setters still run and write the same values.
