# IO::Socket::INET takes `:nl-in`, `:nl-out` and `:encoding`

`IO::Socket::INET.new` ignored the three options, `nl-out` was not a method at
all, and text always went out as UTF-8. All three now work, and `nl-in` and
`nl-out` can be set later. `recv($n)` counts characters as `.chars` does, so a
base character is no longer separated from its combining mark, and bytes that
arrived beyond the ones asked for are kept for the next `recv`, `read` or
`get`.

The promise of `print`, `write`, `print-to` and `write-to` on an
`IO::Socket::Async` is kept with the number of bytes sent, and UDP sockets take
`:enc`.
