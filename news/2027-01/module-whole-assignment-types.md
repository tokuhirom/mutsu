# Assigning a whole array or hash of a module keeps its types

A routine of a module that assigned a whole container of its file, `%h = …` or `@a = …`, could lose what the declaration said
about it: the key type of `my %h{Int}`, the shape of `my @a[3]`, the element type of an `our Int %h`, or an `is default`.
When the program had a variable of the same name, the routine could take the types of that one, or write to it. This happened
silently in v2.0.0 and v2.1.0.

- `%h{$k}++` in a routine now uses the key type of the module's hash.
- `@a = Nil` in a routine stores the element type of the array, and a native array refuses it.
- `temp @a = …` in a module's routine no longer empties the program's `@a`.
- A `:=` in a module's routine is checked against the type of the module's variable.
- When two modules have an `our @v` each, a routine reads its own.
