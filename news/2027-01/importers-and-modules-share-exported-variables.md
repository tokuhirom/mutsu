# An importer and a module share an exported variable again

Seven ecosystem distributions failed after recent name and container changes. Each cause is fixed:

- `our $field is export` in a module without a package declaration, which one of the module's
  routines writes: the importer's `$field` showed the old value (`Net::protoent`,
  `Net::servent`, `User::grent`).
- `token text($text where { $text.chars > 0 })` in a class file: the `where` clause read a package
  variable in place of the parameter (`HomoGlypher`).
- Several `my role Command` candidates of one class body, with the class loaded inside a routine:
  each candidate hid the ones before it (`Audio::Liquidsoap`).
- A captured variable passed to a `Numeric(Str) $b is rw` parameter was not coerced
  (`Notcurses::Native`).
- `EVAL` of a unit whose `BEGIN` evaluates source that declares types refused the names of those
  types (`Red`).
