# `Distribution::Path` and `Distribution::Hash` can be subclassed

`class Distribution::Lib is Distribution::Path { ... }`, from
CompUnit::Repository::Lib, died with "cannot inherit from
'Distribution::Path' because it is unknown" (#21914). Both core distribution
classes were native constructors only, with no class a user class could
inherit from.

They now have catalogue classes with their attributes (`prefix`, `meta`, and
`meta-file` for `Distribution::Path`). A subclass's `new($prefix)` (or
`new(%meta, :$prefix)` for `Distribution::Hash`) runs the parent's
constructor and then builds the subclass from those attributes by name, so the
subclass's own attributes, `BUILD` and `TWEAK` run. A method the subclass does
not define, such as `content`, is answered by the parent's native method.
