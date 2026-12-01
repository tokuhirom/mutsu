# A regex that interpolates a variable no longer re-plans on every match

`$l ~~ / $needle \d+ /` and `$l ~~ / <$rx> /` in a loop paid a parse-cache
round trip on every match, at about 4-5k instructions each (#19684):

- `/ $needle \d+ /` has no source tree once it captures `$needle`, so it goes
  through the string match entry point. That entry point probed the pattern
  for the anchored-subrule shape and a declarative prefix. It then rewrote
  the text to declare `$needle` a match-time lexical, and `parse_regex` marked
  it a second time before it found the plan in its cache. The string entry
  point now keeps the plan per pattern text. The plan is keyed by which named
  scalars are read at match time, the package and the token generation. It
  is kept only when `parse_regex` itself had cached it under exactly those
  inputs. `$needle` is still read where the cursor reaches it, so its value
  can change from one match to the next.
- `/ <$rx> /` ran the interpolation pre-pass, which allocates the
  interpolated text, before it found its parse in the cache keyed by the
  identity of `$rx`'s value. A text whose pre-pass reads no variable is now
  also stored under the text before the pre-pass. The identity check still
  decides each hit, so a rebound `$rx` re-parses.

`bench-regex-match` (`BENCH_DET=1`, JIT on) runs 4.5% fewer instructions and
15% fewer allocations. A loop of `/ $needle \d+ /` matches alone runs 17%
fewer instructions.
