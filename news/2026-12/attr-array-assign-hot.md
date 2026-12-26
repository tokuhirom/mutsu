# Methods that assign whole arrays to attributes run compiled

A method containing `@!items = $list` was never compiled by the specializing
tier: one such statement kept the whole method in the interpreter. `copy` and
`TWEAK` methods, which assign one attribute after another, are the common case.
