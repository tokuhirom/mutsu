# A `~` chain of short pieces no longer allocates twice per link

Since short `~` results became inline strings (no buffer of their own), the
next `~` of a chain (`$.name ~ " has " ~ $.legs ~ " legs"`) turned the inline
intermediate into a flat buffer of exactly its own length and then grew it
for the suffix: two allocations where the old path needed none. An append
to a short inline string that still fits now writes the suffix in place,
and one that overflows copies it into a buffer with room for the suffix.
`bench-class` (JIT off) went from about 53,000 to 30,100 heap allocations
and from 284.7M to 276.4M instructions (#22578).
