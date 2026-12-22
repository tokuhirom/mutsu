# `~~` and a sequence's endpoint honour a user `WHICH`

`Mu.ACCEPTS` is `===`, so two instances of a class that overrides `WHICH`
match when their identities are equal: `V.new(1) ~~ V.new(1)` is True, and
`$start, *.pred ... $end` stops at an equal `$end` instead of running on
(NepaliDateTime, #22966).
