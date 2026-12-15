# `class GraphQL::Enum` in `unit module GraphQL::Types` is known to importers

A module whose own name created a package stub (`GraphQL` for
`unit module GraphQL::Types`) installs a qualified class such as
`class GraphQL::Enum` into that stub, as rakudo does. The type already
resolved at run time, but the importer's parse did not know it, so
`when GraphQL::Enum { ... }` died with "needs parens to avoid gobbling block".
GraphQL now loads.
