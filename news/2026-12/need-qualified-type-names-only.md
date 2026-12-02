# `need M` no longer makes M's types usable by their bare names

`need` loads a module without importing anything, so after `need M` a parameter can name M's types only with their qualified names. mutsu accepted `sub f(Plain $p)` after `need M` because the compile-time parameter-type check harvested the module's declared types under their short names.

A `need` now contributes only the qualified spellings (`M::Plain`). A bare name is `X::Parameter::InvalidType` at compile time, as in rakudo, and `use M` still makes the bare name valid (#19978).
