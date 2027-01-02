# Roles whose constants use imports, and Lists that read late

- A `my constant` in the body of a role reads what the body imports with `use`. Its value was computed before the import was bound, so it saw the bare word (`CSS::Specification`).
- The subs of a role's body find each other when the role's code names, or may name through an `EVAL`, a variable that only the composing class declares (`Shareable`).
- A List made from an iterator, a `gather` or a `.map` and not read yet refuses `.push`, `.pop`, `.STORE` and element stores as a List does, smartmatches as a List, and each `.Seq` of it is a new one that can be read once.
- `List.from-iterator` and `.List` of a `Seq` over an iterator read whole lists as fast as before.
- `.pairs`, `.kv` and the like of a cached `Seq` over an iterator are no longer empty.
- A core type name such as `Map` in a module is the type also where the unit that uses the module imported or declared an enum with a key of that name.
