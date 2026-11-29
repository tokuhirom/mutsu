# An attributive `@`/`%` parameter stores into the attribute's own container

`submethod TWEAK(:@!resources, :%!meta)` binds by assignment, as in rakudo:
the argument's contents are stored into the container the attribute already
holds, and an unpassed parameter stores the empty list over any default. Before,
mutsu replaced the attribute's container with the argument's copy, or with a fresh
anonymous container for an unpassed parameter. So `@!resources.VAR.name` read
`element` (the unsupplied-parameter descriptor) or the caller's `@x` instead of
`@!resources`, and every construction allocated a container only to drop the one
the constructor had just seeded.

The store goes through the same in-place routine as `@!x = list`. It applies when
the class layout knows the attribute is untyped (the existing `PlainArray` store
kind and a new `PlainHash` one); typed and traited attributes keep the general
bind. A construction phase step also records each attributive parameter's layout
slot once per class, so a construction reads the storage key from the slot
instead of probing the attribute map four times per parameter. The steps of
one construction receive the same arguments, so the argument half of the lean
frame's per-call check is answered once per construction rather than once per step.

bench-ctor workload under callgrind (profiling build, per construction): 123.5k →
119.0k instructions (−3.6%), 86 → 82 allocations.
