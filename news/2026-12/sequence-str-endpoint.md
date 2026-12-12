# A Str endpoint stops a numeric `...` sequence

`0 ... "2"` never terminated: the sequence operator compared each generated
Int with the Str endpoint by structural equality, which never matched. The
endpoint check now follows `Str.ACCEPTS`, as rakudo's smartmatch does: a Str
endpoint is compared with the generated value's string form, so `0 ... "2"`
yields `(0, 1, 2)` and `0.5, 1 ... "2.5"` stops at `2.5` (#20585).
