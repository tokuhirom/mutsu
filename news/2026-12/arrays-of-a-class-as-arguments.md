# Arrays of a declared class bind as fast as untyped ones

A parameter such as `Node @nodes`, where the program declares `Node`, no longer
goes through the general binder when the argument declares the same element type.

`.first` and `.grep` with a plain string or integer compare the elements
directly.
