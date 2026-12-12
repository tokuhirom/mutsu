# A parse-time `BEGIN` auto-declares under the unit's `no strict` for a method call too

`no strict; BEGIN { @a.push(3) }; say @a` printed `[]` where rakudo prints
`[3]` (#21249). The `BEGIN` runs at parse time, before the unit's `no strict`
statement has run, so the pragma's mark that a method call on an undeclared
`@a` asks for (#20717) was not in its env; an assignment worked because the
parse-time run already binds the package variables it reaches by name.

When the run reaches such a package variable, it now runs under the `no
strict` mark, which it puts back afterwards.
