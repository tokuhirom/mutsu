# A nested BEGIN that wraps a routine of its scope runs at parse time

`BEGIN &inner.wrap(...)` inside a routine body used to stay in the BEGIN-time
prologue: the loader installs the scope's routines for a parse-time run only
and takes them out again, so a wrap made on that copy would have been lost.

ADR-20879 R1 gives such a routine a static prototype keyed by its declaration
site. Each routine declaration now carries a site (a hash of its unit's text and
the offset of its name, so a re-parse or the bytecode cache keeps it). After the
parse-time run the loader moves the wrap chain off the name-keyed wrap tables
into the site's prototype, and every registration of the declaration at run time
starts from it: each entry of the scope gets the wrapped routine, and a run-time
wrap of one entry's routine stays on it. While a prototype exists, a TRIR chunk
steps aside like it does for any wrapped routine, so an inlined call cannot skip
the wrap.

`t/control/begin-prologue-inner-calls.t` keeps one BEGIN in the prologue instead
of two (the `add_dispatchee` one, the next slice).
