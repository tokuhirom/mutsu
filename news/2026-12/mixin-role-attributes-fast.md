# Objects with a role mixed in read their attributes faster

When a role was mixed into an object with `but` or a runtime `does`, the
role's own attributes were stored outside the object's attribute layout.
Every accessor call and `$!x` read on such an object then took the slower
lookup by name, and call sites could not remember the answer. The object
now takes on the mixin type's full layout. A small role method called on
such an object costs about a quarter less, the same as on a class that
does the role directly, and XML::Class parses Audio::Hydrogen's song file
with about 6% fewer instructions.
