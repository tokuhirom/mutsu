# An expression assignment through a bound missing hash entry itemizes

`my $p := %h<g>; $p //= {}` (and `($p = {})`, `$p ||= []`) stored a bare Hash
in the new entry: the expression-form assignment materialized the deferred
entry with the value as it came, while the statement form itemizes it into the
entry's Scalar. The bound `$p` then reached an `is rw` parameter as an
aggregate with no container, and TOML::Thumb's `walk-key($ptr is rw, ...)`
died on every `[table]`. Both forms now store the same itemized value (#21441).
