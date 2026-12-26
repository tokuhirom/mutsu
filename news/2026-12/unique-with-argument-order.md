# `unique(:with)` asks the new value first

The comparator of `.unique(:with(...))` and `.repeated(:with(...))` gets the new
value and then the one seen, as in Rakudo, also on a Supply; `.squish` keeps
asking the other way round. `(1,2,3).unique(:with(* %% *))` is `(1)`.
