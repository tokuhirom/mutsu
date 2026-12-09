# An instance's `isa` and a `Version` subclass's accessors come from rows

The instance method dispatcher no longer answers `isa`, or a `Version`
subclass's `parts`/`plus`/`whatever`, by name. `Mu.isa`'s row now covers an
instance of a user class as well as a type object, and the `Version`
accessors reach the carried version through the general redirect every
built-in subclass uses (ADR-11276 §9.224).
