# `return-rw` of a Proxy runs its FETCH once

As in rakudo, `return-rw` now runs a returned Proxy's FETCH once while still
handing back the Proxy itself. Red's `.^create` relies on that FETCH to load
the new row, and its t/028-events waited forever for that row's SELECT
event (#22449).
