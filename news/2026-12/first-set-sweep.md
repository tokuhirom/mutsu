# The first-character scan sweeps a small set and walks a slice

An unanchored scan that has no literal prefix narrows its candidate starts with the pattern's
first-character set. It walked the subject one character at a time, indexing `chars[i]`
through a `RangeInclusive`, at about 14 instructions per character. On a 128K-character
subject scanned nine times, that walk is most of the work.

Two changes:

- When a pattern's first set, together with the `\r` the scan always admits, holds at most
  four ASCII characters (a literal's first character, `:i` of one, a short alternation), its
  prefilter now records them once per pattern. The scan then skips a run of rejected ASCII
  characters 32 at a time, with a branch-free test of equalities and a shift, and walks
  exactly as before from the first character that is not rejected. Dense sets such as `\w` get
  no sweep and pay nothing extra.
- The walk itself iterates the window as a slice, with no bounds check and no range
  bookkeeping per character.

Callgrind Ir, `BENCH_DET=1`, warm: `bench-regex-split-subst` −2.09%, `bench-regex-long-subject`
−1.84%. No other row moved by more than 0.71%. An earlier attempt that tested up to four
*ranges*, worked out on every call, made every row slower: it does not vectorize on the
baseline x86-64 target, and the per-call setup cost more than the scan.
