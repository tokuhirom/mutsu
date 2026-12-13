# An omitted multi parameter typed by an imported enum short name binds the enum

A module that imports `enum LogP6::Level is export` and declares
`multi sub filter(Level :$level, ...)` bound an omitted `:$level` to a
nameless type object called `Level` when the module loaded from the
precompilation cache (the plain-sub form and a cold load were right). LogP6's
`has LogP6::Level $.level` then refused it. The omitted value now follows the
imported short name to the type it names, as the body's own `Level` does
(#21630). LogP6's `t/00-factories.t`, `t/00-filter.t`, the three
`t/00-logger-wrapper-sync-*.t` and `t/00-writer-async.t` now pass, cold and
warm.
