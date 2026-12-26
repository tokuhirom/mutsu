# `run(..., :in, :out, :merge)` captures the output

A child started with `:in` and `:merge` ran, but `.out` was empty. It now holds
both streams of the child, as it already did without `:in`. A stream that is
not captured answers the undefined `IO::Pipe` for such a child too.
