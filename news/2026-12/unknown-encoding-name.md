# An unknown encoding name is refused (#23623)

`open`, `slurp`, `run`, `shell`, `Proc::Async.new` and `.encoding` on a handle
or a pipe throw for a name that names no encoding, instead of reading the text
as UTF-8. `.encoding('latin-1')` on a binary pipe (`run(..., :out, :bin).out`)
now makes it a text pipe in that encoding.
