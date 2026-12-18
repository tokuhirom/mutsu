# A third batch of hot value checks skips the general view

ADR-22594 slice 3, part 3: local-cell adoption, the dispatch key of a plain instance argument,
instance truthiness, scalar-store itemization, GC edge tracing, container-type metadata lookup,
the raw invocant class name, sigil-bind deitemization, `Array`/`List` type names, aggregate
definedness and array truthiness now answer from the tag or the instance header before they build
a general view. `view_kind` calls on the reduced Grid-graph run went from 26.1M to 22.8M (the
base before slice 3 was 38.1M).
