# Lower fixed costs for a small `.map`

Consuming a deferred `.map` over a short list paid a few fixed costs on every
call that did not depend on the list: three binary searches of every method
name to classify the consuming method, a walk of the callback's body when the
callback was a fresh closure (a `*.method` literal in a loop), and a
`String`-keyed hash table for each `ObjAt` that `.WHICH` builds. The method
flags now come from one hash probe, the body walk is memoized on the block's
compiled code, and an `ObjAt` gets its attribute under the interned key.

`@a.map(*.WHICH).join` over a two-element array went from about 55.6k to 51.9k
instructions per call. The rest of the gap to rakudo and rakupp is tracked in
#22833.
