# File handles: line separators, buffered writes and lazy line iterators

- A `:nl-in("\n")` separator ends a CR-LF line as well, so no `\r` stays at the
  end of the line. An empty separator never matches; it used to split the file
  into characters. `.words` splits at white space whatever `nl-in` says.
- With `:out-buffer`, a `.write`, `.seek` or read after a `.print` comes after
  the pending text. The pending bytes used to be written last.
- `$handle.lines.iterator` and `$handle.lines.map(...)` read one line at a
  time; the first pull used to read the whole file.
- `IO::Path.comb` honours `:enc`, `.Supply` of a handle decodes with the
  encoding of the handle, and a decode error in `.slurp` is reported as one
  instead of as "Failed to open file".
- An `IO::CatHandle` follows the same rules, calls `on-switch` once when it has
  no sources, and answers an encoding by its registered name. Its constructor
  takes `:encoding` only; `:enc` is ignored, as in Rakudo.
