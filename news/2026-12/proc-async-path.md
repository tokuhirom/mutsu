# Proc::Async.path

`Proc::Async` gained rakudo's `.path` accessor: the program, the first element
of `.command`. Proc::Async::Timeout builds its timeout exception with
`command => self.path`, so its timeout test died with `X::Method::NotFound`
instead of throwing `X::Proc::Async::Timeout` (#21510).
