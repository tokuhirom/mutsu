# Declarator slangs run their actions before their package composes again

Two earlier changes (ADR-19903, #19923 and #19927) ran a declarator slang's
actions in process, when the parser reached each production. That broke
Qwiratry (11 test files) and the slang test of Grammar::BNF (#19948).

Rakudo composes a package when its body closes, during the parse. A
`transformer`'s HOW therefore collects the molds its `mold` actions just
registered, before the next transformer's molds are parsed. mutsu composes
packages only when the unit runs. With every action already run at parse time,
the first transformer collected the molds of the whole file, and the later ones
collected none.

Declarator slangs go back to the activation interpreter. Their actions are
replayed at run time, each just before its package composes, which is the
order rakudo has. Running them in process waits until mutsu composes a package
at parse time (#19959).

The tests that pinned what only the in-process route did, an action's effects
visible to a parse-time `BEGIN` and a role mixed into the installed method,
come back with that change.
