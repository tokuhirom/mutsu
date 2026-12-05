# `.Seq` and `.iterator` are answered by their rows alone

The VM checked for `.Seq` and `.iterator` by name before the method table.
The `Any.Seq` and `Any.iterator` rows already answer the same shapes, an
`Array`'s element containers included, so the checks are gone (ADR-11276
§9.208). One shape relied on them: `(1, 2, 3).lazy.Seq` now stays lazy
through a `Seq` pull on the lazy step instead of being reified.
