# `get_value`, `next-repo`, `Variable.var` and `IO::Path.SPEC`/`CWD` assignments are lvalue rows

Assigning to `Attribute.get_value($obj)`, a repository's `next-repo`,
`Variable.var` in a trait handler, and the read-only `IO::Path.SPEC`/`CWD`
moved from by-name arms in the method-lvalue path into the lvalue rows of
ADR-11276 §9.239, on the owners Rakudo declares them. A user subclass of a
repository class reaches `next-repo` through its MRO instead of a marker
attribute. Behaviour is unchanged (ADR-11276 §9.241).
