# A `for` loop over a `gather` binds its parameter without re-interning it

A `for` loop over a `gather` is suspended at each `take` and re-entered on
every pull, so its entry setup runs once per element. That setup copied the
parameter's name into a fresh `String` and re-interned it for each env write,
each readonly mark and the saved outer binding. It also looked the topic up by
name. The parameter's `Symbol` now comes from the chunk's pre-interned
constants, the saved binding (`ForParamRestore`) keeps `Symbol`s, and the topic
uses the well-known `_` symbol.

On a standalone copy of Math::Sequences' `strict-partitions`
(`@A000793[^36]`, callgrind), `Symbol::intern` calls dropped from 330k to 143k,
and total instructions fell by 1.5%. Refs #19680.
