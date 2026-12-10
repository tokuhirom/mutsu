# A BEGIN calling a routine with smiley-typed parameters runs at parse time

A `BEGIN` that calls a routine whose parameters are typed `Str:D`, `Int:U`
or with a coercion type (`Int(Cool)`, `Str:D(Cool:D)`) used to stay in the
BEGIN-time prologue. The loader's reach check read the written type
(`Str:D`) as one type name, which is no core type, and refused it.

The check now splits a written type into the types it names, each without
its smiley, before it looks them up (#20898).
