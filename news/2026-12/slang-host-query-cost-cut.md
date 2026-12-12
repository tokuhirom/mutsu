# A slang-host query no longer rescans its whole unit

Since Slang::Tuxic's `methodop` began running on the slang host (#21164), a cold parse of
Text::CSV asks the host 236 times. That parse went from 0.21 s to 0.85 s (#21399). Profiling it
showed most of the time went to work that scaled with the size of the unit, not with what each
query did:

- Code-point and grapheme positions were converted by segmenting the unit's text from its start,
  on every query and on every Match position read. Text::CSV's source has non-ASCII characters,
  so the ASCII fast path never applied. That was 60% of all instructions. A text of 4 KiB or more
  now remembers whether every grapheme in it is a single code point, compared by content. When
  that holds, both conversions are the identity.
- `Grammar.parse`/`subparse` copied its subject into a fresh `String` on every call. So the regex
  engine's subject cache, which is keyed on the `Str` payload, never matched, and every parse
  collected the unit's chars again. The subject is now the argument's own payload, primed in that
  cache, and the slang host hands the same `Str` to every query in a unit.
- A shim cursor copied the unit text, then walked it from the start to slice out what it matched.
  It now shares the subject and slices from the cached chars.
- A query whose slang roles the host had already composed still made a compose-only call into the
  Raku side, which recomputed the role key. The host now remembers the roles it composed.

The cold Text::CSV parse fell from 76.7G to 11.7G instructions (debug, callgrind) and from 0.85 s
to about 0.48 s (release). The issue's target is 0.32 s. What remains is a fixed cost per query of
about 0.8 ms in release, split between the token's own `subparse` and the host entry's setup.
