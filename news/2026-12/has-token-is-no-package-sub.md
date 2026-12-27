# `G::word()` does not call the `token word` of a grammar

A rule of a grammar is a method of it, so `G::word()` names nothing and dies
with "Could not find symbol '&word' in 'G'". It ended without a word before when
nothing used its value. An `our token` is a routine of the package: `G::word()`
finds it now, and `G::word($cursor)` matches at the cursor (#24889).
