# `run` and `shell` keep the bytes of the output

A pipe from a child process read as empty as soon as one byte of the output was
not valid UTF-8, even with `:bin` or `:enc` (#23573). Now:

- `run("cat", "photo.png", :out, :bin).out.slurp` has every byte, and so have
  `:err`, `:merge` and a pipe passed on as the `:in` of another process.
- `:enc` applies to `.slurp`, `.get`, `.lines` and to what is printed to `.in`. An
  encoding that does not exist is an error.
- Output that is not valid in the encoding is an error when it is read as text, as
  in Rakudo, instead of an empty string.
- Pipes have `.read`, `.getc`, `.readchars`, `.words`, `.Supply` and
  `.lines($limit)`, and `:!chomp` keeps the line ends.
