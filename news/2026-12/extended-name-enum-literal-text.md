# `:sym(ENUM)` names a rule by a literal enum value's Str

A routine or rule name may end in a colon pair with a parenthesized value,
such as `token data:sym(NAWS)`. rakudo names the rule by the value's `Str`. When
the value was an enum value the parser could not evaluate yet, the declaration
failed with "Adverb sym not allowed". That covered every enum imported from a
module.

The parser now records the name text of each enum value declared with a
literal value: a `Str` value gives its string, and an `Int` or implicit value
gives its key. A module scan carries the texts of the enum values the module
exports to each importer. So `use Constants; token d:sym(NAWS) { … }` names
the candidate `d:sym<naws>`, and its action method matches it.

An enum value computed by an expression (`'NAWS' => 0x1F.chr`) is still unknown
while a module is parsed. That case keeps #20670 open.
