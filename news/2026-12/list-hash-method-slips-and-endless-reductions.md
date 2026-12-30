# Slips from `:as`, object hashes in `~~` and endless reductions

- A `Slip` that the `:as` mapper of `.classify` and `.categorize` answers is
  flattened into the bucket, and `Empty` leaves the bucket empty.
- `$key ~~ %h` finds the keys of an object hash (`my %h{Any}`) by identity.
- `[+] 1..*`, `[max] 1..*` and `(1..*).reduce(&infix:<+>)` are `Inf`, where
  they were computed from the first million elements. `[-]`, `[*]` and `[~]` of
  an endless range are refused, and `.nodemap` refuses a lazy list.
- `any(1, Int).Str` warns and stays a junction, where it became `""`.
- `».method`, `.deepmap` and the like refuse a value that the type of a typed
  hash does not take.
- `.head` of an unread `Seq` takes a fractional or a `Str` count.
- `.grep(True)` fails at the call, and `.first(True)` answers a `Failure`.
