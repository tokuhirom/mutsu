# A gather pull syncs its locals to the env by symbol

After each pull, a `gather` body's locals are written back to its env so the
suspended coroutine's env stays coherent, and a fresh start seeds them from
it. Both steps went by name: each local's `String` was cloned and interned
again on every pull. They now use the chunk's pre-interned `locals_sym`. A
hand-built chunk without symbols still goes by name. A nested-gather loop
benchmark (20,000 gathers, 22,000 pulls) drops 1.6% of its instructions
(#19680).
