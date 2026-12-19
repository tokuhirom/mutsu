# Cheaper role copies and `:sym` lookups

A role's precompiled body was copied whole every time its definition was
copied, which happens on every composition. It is now shared. Static token
resolution also stopped building a fresh substring searcher for each
candidate name's `:sym<...>` adverb and each `<sym>` assertion.

On a fixed-order version of the Armenian number-word benchmark from Anton's
application benchmarks, where each language is a grammar mixin, these remove
about 4.6% of the instructions.
