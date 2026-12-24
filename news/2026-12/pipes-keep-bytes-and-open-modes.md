# Pipes keep their bytes, and `open` follows its flags

The output of `run(..., :out)` and `shell(..., :out)` is kept as bytes. Output
that is not UTF-8 used to read as empty: a `:bin` pipe now answers it, a text
pipe decodes it with `:enc`, and malformed text is an error. A pipe also has
`.read`, `.words`, `.comb`, `.split` with a regex, `.getc`, `.readchars`,
`.opened` and `.Supply`, `.lines` and `.words` take a limit, and `:!chomp` works.

`open` creates and empties a file only when its flags say so. `:w, :create` left
old content behind, `:truncate` was ignored, and `:mode<wo>` and `:append` created
a missing file. `:append` alone opens for reading, as in rakudo.

`spurt` and `.write` write every byte of a `buf16` or `buf32`, `.lines(0)` and
`.words(0)` read nothing, `.slurp(:close)` closes the handle, `symlink` makes the
target absolute unless given `:!absolute`, and `.readlink` answers the target as
the link holds it. `IO::CatHandle` dies on a file it cannot open (#23513).
