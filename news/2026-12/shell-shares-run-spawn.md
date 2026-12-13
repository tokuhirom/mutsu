# `shell` spawns through `run`'s path, so `:in` and `:merge` work

`shell` had its own copy of the spawn code, which waited for the child at
once and never opened a stdin pipe: `shell 'sort >> log', :in` returned a
`Proc` whose `.in` was `Nil`, and `:merge` did not capture stderr into `.out`.
MongoDB::Log does exactly that at load time, so the REA dist MongoDB failed to
load (#21785).

As in rakudo, where `shell` is `run` of `/bin/sh -c $cmd`, `shell` now builds
that argument list and goes through the same spawn routine as `run`. `.in` is
a live `IO::Pipe`, `:in` with `:out` reads the output back, `:merge` captures
both streams, and `.command` is `("cmd",)` like rakudo's.
