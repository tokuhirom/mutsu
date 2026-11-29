# A TRIR reseed keeps a free variable that did not change

A TRIR routine re-reads its free variables after every call it makes, because
the callee may have written one (ADR-0110 §3.1). On the cached path that re-read
cloned each binding's value into its slot and released the copy the slot held
before, even when the two were the same word. JSON::Fast's `str-escape` has five
free variables (its escape tables) and makes one call (`text.NFD`), so every
escaped key and string paid five clone/release pairs for nothing.

The reseed now compares the slot with what the binding holds, under the same
locks `ContainerCell::load` takes, and reloads only a slot whose binding moved.
An in-place write (the same list, mutated) needs no reload: the slot shares the
list. A rebind or an assignment changes the word and is reloaded as before.

On `bench-json-fast-encode` (callgrind, profiling build, warm cache), the
reseed's own cost fell from 3.14M to 1.39M Ir and the run from 354.2M to
350.7M Ir (-1.0%). `t/vm/codegen/adr0110-trir-reseed-after-call.t` pins the
four cases (no write, in-place write, rebind, assignment) against rakudo.
