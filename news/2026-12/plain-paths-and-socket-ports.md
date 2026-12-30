# Paths with a closing slash, and `:port<8000>`

- A path is opened and stated without `.` segments and without repeated or
  closing slashes, as Rakudo does: `"/etc/hostname/".IO.e` was False and
  `"notes.txt/".IO.slurp` died. Error messages name that path too:
  `"./x".IO.slurp` says `/cwd/x`, not `/cwd/./x`.
- `IO::Socket::INET.new` takes an allomorph as `:port` and `:localport`
  (`:localport<8000>`); it was refused as out of range.
