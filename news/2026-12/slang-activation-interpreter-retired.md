# The slang activation interpreter and the slang replays are retired

Since ADR-0026, a `use` of a slang module could start a second interpreter on its own thread. That
interpreter ran the module's load, handed the parser the slang, and stayed alive as the slang host.
The unit then replayed what the host's productions did: the classes they minted (ADR-13370), their
actions' effects (ADR-17243) and a package declarator's bindings (ADR-17741).

Every slang now runs on the program interpreter, which loads the module when the parser reaches its
`use` (ADR-17558) and hosts its productions through nested calls. The last routes to the second
interpreter are gone:

- A module's declarator slang: its packages compose at parse time (#20158).
- An `EVAL`'s declarator slang: likewise (#20171).
- A `Str.AST` unit's declarator slang: likewise (this change).
- A slang `use` after a `BEGIN` that cannot run at parse time: it now loads at parse time too
  (ADR-17558 §7.20). Its load runs ahead of that `BEGIN`, a temporary divergence from rakudo
  recorded as `docs/rakudo-divergences.md` C18 until #20166.

So the activation interpreter, its host thread and channels, and the three replays are deleted. A
slang module's load also no longer runs twice. A slang `use` the parse cannot load at parse time
(`:from`, or arguments the compile cannot evaluate) is now a compile-time error.
