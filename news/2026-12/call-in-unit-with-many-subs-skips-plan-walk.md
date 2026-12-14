# A call in a unit that declares many subs no longer walks every declaration

Some calls do not take a call cache: for example, a call to a sub whose body
holds a `use`. Under the static-outer latch, such a call asked whether the
calling chunk declares a static-view routine of that name by walking every
sub-declaration plan of the chunk. A `&name` read and a lexical-sub capture
walked the plans the same way. In a unit with thousands of `sub` declarations,
each of those calls paid thousands of comparisons.

A chunk now keeps a name index of its plans (`CompiledCode::sub_decl_plans_named`).
The index is built on first use and is never encoded.

`sub f { use Test; 1 }` called in a loop, from a file that declares 2,000 other
subs, goes from 31.1K to 11.0K instructions per call (release, callgrind slope
over 1,000 vs 5,000 calls). The time no longer grows with the number of subs:
4,000 calls take 0.008 s with 2,000 subs and with 8,000 subs, where they took
0.02 s and 0.056 s before.
