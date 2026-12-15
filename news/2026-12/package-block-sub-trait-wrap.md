# A trait's wrap on a sub in a `module` block is seen by its sibling subs

A `sub` declared inside a `module N { ... }` or `package P { ... }` block is
registered again when the block's body runs. That second registration was
taken for a mainline block's routine shadowing a unit-level one (ADR-20766),
so every call from a sibling sub switched back to the first registration,
the one from before the traits ran. A trait's `.wrap` was lost there, and
NativeCall's `is native` sub ran its `{ * }` stub body ("Type check failed
for return value; expected int32 but got Whatever"). A routine whose own
body is unit-level is no longer recorded as a block shadow.
Crypt::SodiumPasswordHash and Crypt::SodiumScrypt pass again.
