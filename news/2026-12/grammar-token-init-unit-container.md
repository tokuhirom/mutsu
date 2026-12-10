# A grammar token's INIT runs among the unit's INITs

An `INIT` or `CHECK` written in a code block of a grammar's `token`, `rule` or
`regex` was lifted only to the grammar body's level. It therefore ran when the
prologue composed the grammar: after the mainline statements before the
grammar when there was no prologue, and, once a parse-time `BEGIN` reached a
unit variable, against another container than that variable's
(`my @a; @a.push(0); grammar G { token TOP { a { INIT @a.push('init') } } }; BEGIN @a.push('begin'); say @a`
said `[begin 0]`, rakudo `[begin init 0]`).

Such a phaser now moves to the unit's top level the way a phaser written
directly in the grammar body does (#10552): it is taken out of the
declaration's tree and pattern text together, runs inside a re-entry of its
package among the unit's INITs, and stores its value in a unit-level slot the
code block reads (#20864).
