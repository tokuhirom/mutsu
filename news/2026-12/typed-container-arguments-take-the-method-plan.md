# Passing a typed container to a method no longer takes the slow call path

A method call whose argument was a typed `Array` or `Hash` (an attribute
declared `has C %.children`, a `my Int @a`) had no key in the method-call
plan cache. The cache keyed an argument by its type alone, and a typed
container's binding also depends on its element type. So every such call went
through the full method dispatch.

The key now also carries the container's element, key and declared type
names. A plan decided for one typed container replays only for a container
with the same type metadata. A differently typed or untyped container at the
same call site gets its own plan.

`$u.m($t.children)` with `has Trieish %.children` went from 25,800 to 8,600
instructions per call. The reduced Anton Trie-creation benchmark went down
about 2%.
