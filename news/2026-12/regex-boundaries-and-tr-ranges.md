# Regex boundaries, `\v` in a class and `tr` ranges follow Rakudo

- Under `use v6.e.PREVIEW`, a boundary other than `<|w>` and `<|c>` is an
  `X::Syntax::Regex::UnrecognizedBoundary` at compile time. In 6.d any name is
  accepted, with `?`, `!` or `.` in front as well.
- `<[\v]>` no longer matches CR LF, which `\v` alone does.
- `tr/../x/` and `tr/a../x/` are compile errors: a range needs a character on
  either side. `tr/\n-b/x/` is refused like `tr/a-b/x/`.
- A string that `throws-like` evaluates is read in the language revision of the
  file that calls it.
