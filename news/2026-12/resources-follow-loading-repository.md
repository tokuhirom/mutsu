# `%?RESOURCES` follows the repository that loaded the module

mutsu used to find a module's distribution by walking up from its source file
to the nearest `META6.json`. Under `-I lib`, that adopted the `META6.json` of
the checkout above `lib`. A declared resource that a build step was meant to
generate then had a path that did not exist, and
`with %?RESOURCES<minisat>.IO { .chmod(...) }` threw from a `BEGIN`.
SAT::Solver::MiniSAT failed to load that way. The same walk also gave `-e`
code beside a `META6.json` a populated `%?RESOURCES`.

Rakudo's rule is narrower: the distribution belongs to the repository that
loaded the unit. For a FileSystem repository on prefix `P`, `P/META6.json`
is the manifest when it exists, and each declared resource sits under
`P/resources` whether or not the file exists. Otherwise the distribution is
synthesized from `P`, and its resources are the files that exist under
`P/../resources`.

mutsu now follows that rule. The resolver reports the distribution root of
the repository that found each file, and the load records the distribution
against the source file (`source_distributions`). Every `%?RESOURCES` lookup
for a routine's file reads that record. A bundled battery still carries the
resources its `META6.json` declares, as an installed distribution would. A
file no repository loaded (the program, `-e`, an `EVAL`) has no distribution,
so `%?RESOURCES` is `Nil` there. SAT::Solver::MiniSAT now loads under
`-I lib`, as on rakudo.
