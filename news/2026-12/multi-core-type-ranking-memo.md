# Ranking multi candidates typed with core types reuses its type answers

The narrowest-first scan that picks a multi's winner compares the declared
types of the candidates on every call: "is `Str` narrower than `Positional`",
"is `Bool` narrower than `Str`". The conformance memo answered that once per
pair only for classes and roles the program registers; between two core
types it walked the type hierarchy each time, about 6,000 instructions per
question. JSON::Unmarshal's `_unmarshal`, whose candidates are typed `Str`,
`Bool`, `Rat`, `Numeric`, `Positional` and `Associative`, asked 680,000 such
questions in Test::META's `t/020-internals.t`, a fifth of the run.

The answer between two core type names is now remembered while nothing in the
program redefines either name: no class, role, enum or subset of that name is
registered, the scope binds the name to nothing else, and no package aliases
it. A registry change drops every remembered answer. `t/020-internals.t` went
from 21.85G to 17.71G instructions (-19%) on a release build.
