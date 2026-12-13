# A method's role on a lazy list is registered with its owner

On a lazy list, `map`/`grep` may append a stage, the laziness-preserving
coercions (`Seq`, `List`, `list`, `Array`, `cache`, `values`, `lazy`) may
keep the receiver lazy, a lazy `join` renders a placeholder, and `sink` is
reified by the lazy step only. The VM's forcing lanes and the interpreter's
lazy step tested those method names in two places. They now ask
`method_table::lazy_role`, registered by the owner Rakudo declares each method
on and found through the reported type's MRO as pulls are, with a unit test
that each entry is declared by Rakudo. ADR-21132 slice 3, part of #11276;
behaviour is unchanged.
