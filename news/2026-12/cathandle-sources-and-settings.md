# IO::CatHandle takes every kind of handle

- `IO::CatHandle.new(@files)` works when the array holds open handles; before,
  it could try to open a file named `IO::Handle<…>`.
- A process's output (`$proc.out`), another cat handle and an instance of your
  own `IO::Handle` subclass can be among the files.
- `:nl-in($in)` with a list in a variable separates lines as the list says, for
  `IO::CatHandle` and for `$handle.nl-in: $in`.
- `.open` returns the cat handle itself, `.slurp(:bin)` returns bytes, and
  `.raku` is written as Rakudo writes it, so it can be read back.
- An error thrown by the `:on-switch` callback is no longer lost; a callback
  that takes three arguments is refused.
