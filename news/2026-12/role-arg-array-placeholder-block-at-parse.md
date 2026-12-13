# A role argument block with an `@^a` or `%^h` placeholder composes at parse time

`class C does Q[{ @^a.elems }]` kept the class's compose for the run: the
check that a role argument reaches nothing of the unit took the block's array
or hash placeholder for a unit variable, though it accepted `$^a`. Every later
`BEGIN` was then held in the prologue behind the class. The placeholder is now
the block's own parameter there too, so the class composes when the parser
closes it (#20911 slice 1).
