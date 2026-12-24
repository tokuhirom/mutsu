# `.flat($levels)` flattens arrays and hashes

`(1, [2, [3]]).flat(1)` gives `(1, 2, $[3])`: a bare array or hash in a list is
flattened like a list, as `.flat` without a level already did. `:hammer` also
flattens the hashes in an array.

`.base` of a Rat drops the zero that rounding the last digit can leave:
`0.1.base(2)` is `0.00011` (#23679).
