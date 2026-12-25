# Repeated name lookups at one site answer from the value or the symbol

Lookups that gave the same answer on every call at one place now settle
early (#23856):

- The argument key of a multi or a planned method call reads a plain value (an
  instance, a type object, a built-in scalar, an array or a hash) from its tag,
  also behind a variable or in a named argument. A typed container's marker no
  longer builds and interns a string per call.
- A type constraint that can only mean its own type (`Int`, `Bool:D`, a
  registered class no capture, alias or lexical type takes over) is classified
  once per name instead of being scanned at every check.
- A bare word under a `use` that no import binds as a routine is remembered at
  its site, so `Int` or `Whatever` is no longer looked up as a term first.
- The index that rules out a relative compound type name is built only after
  64 questions about one state of the type tables, not again after each type a
  module load registers.
