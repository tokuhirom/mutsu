# Proc::Async streams follow rakudo

The output supplies of a `Proc::Async` behave like other live supplies:

- Every `Supply` method makes a working stage over `.stdout`, `.stderr` and
  `.Supply`, in a tap, a `whenever` or a `supply` block. `head`, `tail`, `zip`,
  `merge`, `reverse`, `minmax` and others delivered nothing. `.Promise`,
  `.list`, `.Array`, `.Channel` and `.wait` read the stream as it comes.
- A process that does not start quits its streams, so a `quit` handler runs, and
  a promise, list or channel made from one no longer waits forever. As in
  rakudo, a tap without a `quit` handler ends the program then.
- `:enc` works for the merged `.Supply` and for a tap that runs while the
  process does, and `:!translate-nl` for each stream.
- `bind-stdout` and `bind-stderr` hand the file to the process itself, and
  `bind-stdin` takes an `IO::Pipe` or the output of another process.
- `.print`, `.say`, `.put` and `.write` answer a promise for the number of bytes,
  `.kill` answers the signal, and wrong arguments are refused. `:arg0` is
  supported.

`lines`, `words`, `get` and `getc` as subs read an `IO::Pipe` and an
`IO::CatHandle`, and `$pipe.lines(:!chomp)` keeps the line breaks.
