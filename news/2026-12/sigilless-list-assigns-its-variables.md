# A sigilless name bound to a list of variables assigns them

`my \t = ($p, $q); t = (3, 4)` now assigns `$p` and `$q`, as in Rakudo, and so
does a sigilless parameter given `($p, $q)` (#23661). A list of values stays
read-only.
