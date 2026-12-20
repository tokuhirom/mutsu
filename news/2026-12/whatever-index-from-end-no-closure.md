# `@a[*-1]` and `@a[^(*-1)]` no longer build a closure

A from-end subscript whose WhateverCode is only `* - k` (or `^(* - k)`) on a
plain, eager, unshaped array now resolves the index from the array's length
directly. The ordinary route built the `*-k` closure (capturing the creating
scope) on every evaluation and then called it with `.elems`; that cost about
22k instructions for a one-element read, against about 1.4k for `@a[@a.elems - 1]`.

Every other shape (another closure body, a negative effective index, a lazy or
shaped array, a lexically redefined `infix:<->`) keeps the closure. Found in the
`make` method of the ADR-22739 trie fixture (`benchmarks/spec-tier/trie-merge.raku`),
which reads `@chars[*-1]` and loops over `@chars[^(*-1)].reverse`.
