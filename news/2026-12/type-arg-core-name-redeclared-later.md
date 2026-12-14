# A core type argument stays the core type before a later redeclaration

`sub e($x --> R[Int])` followed by a block that declares `my constant Int =
Str` failed to compile with "Undeclared routine: Int used at line 2". The
compile-time type-argument check treats a type the unit declares further down
as not visible yet, which is right for the unit's own new types, but a core
type name is visible from the setting until the redeclaration (#21606).
