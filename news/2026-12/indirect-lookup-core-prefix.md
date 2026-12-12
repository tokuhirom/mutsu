# `::("CORE::Int")` resolves in the setting

An indirect lookup of a `CORE::`-qualified name failed with
`X::NoSuchSymbol` (`::("CORE::Int")`, `::("CORE::Nil")`), while the bareword
`CORE::Nil` worked: the qualified-name visibility gate took `CORE` for a
package that was never loaded. A leading `CORE::` in `::(...)` now resolves
the rest of the name in the setting -- a core type, `Nil`, `IterationEnd`,
or a core routine (`::("CORE::&say")`) -- and a name the setting does not
hold, such as a program's own class, stays no symbol. The bareword
`CORE::` form has two remaining differences, tracked in #21346. (#21336)
