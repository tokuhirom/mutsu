# A bareword `CORE::Name` resolves in the setting

`CORE::IterationEnd` died with "Could not find symbol '&IterationEnd'", and
`CORE::Foo` handed back a program's own `class Foo`, which the setting does
not hold. A bareword `CORE::` name now resolves through the same setting
lookup as `::("CORE::Name")`: a core type, `Nil`, `IterationEnd` or a core
routine, and a program's own type reads as `Nil`, as rakudo's stash lookup
misses it. (#21346)
