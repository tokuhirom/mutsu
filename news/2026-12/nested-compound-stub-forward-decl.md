# A nested stub of a defined type no longer replaces it

`class Gen { method m { class Gen::Table { ... }; Gen::Table.new(@a, @b) } }`
followed by a top-level `class Gen::Table` with its own `method new(@sc,
@style)` (Terminal::Table's `Generator.rakumod`) died with `Default
constructor for 'Gen::Gen::Table' only takes named arguments`. The stub,
declared inside package `Gen`, was registered as an empty class
`Gen::Gen::Table` and then took the written name `Gen::Table` over, so the
method constructed it instead of the definition. A nested stub whose written
name already denotes a type now only forward-declares that type, as in
rakudo, where the stub is installed at `Gen::Table` and the top-level class
is its definition (#20524).
