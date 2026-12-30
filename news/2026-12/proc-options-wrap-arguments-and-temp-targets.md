# `Proc.new(:out)`, the words of `run`, and what `wrap` and `temp` take

- `Proc.new(:out)`, `:in`, `:err`, `:merge`, `:bin` and the other stream options
  work with `.spawn` and `.shell`, which answer whether the program started.
- `shell(:out, 'cmd')` takes the named argument first. `run` without a command is
  refused, and an undefined word is an empty string with a warning.
- `(temp $o.x) = 3` and `(temp $o.x)++` work, and `temp $x := 5` names the
  binding as the error.
- `.wrap` refuses anything but one `Callable`; a block without a signature
  refuses named arguments as a wrapper too. `nextcallee` in a method answers the
  next `Method`.
- `callsame(5)`, `nextsame(5)`, `lastcall(5)`, `nextcallee(5)`, `make()` and
  `emit(1, 2)` are refused at compile time (#25726).
