# `%h.map` callbacks can write a Pair's value

`%h.map`, `%h.grep` and `%h.first` now hand their callback Pairs that hold the hash's own element
containers, as rakudo does, so `%h.map({ .value = $x })` writes the hash instead of dying with
`Cannot modify an immutable Int` (#21876). Intl::BCP47's language-tag lookup relies on it.
