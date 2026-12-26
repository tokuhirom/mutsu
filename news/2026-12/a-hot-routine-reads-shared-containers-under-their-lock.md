# A hot routine reads shared containers under their lock

A routine called often runs a specialized body, and some reads in it looked at
an array or a hash without the lock that keeps other threads from restructuring
it: `.elems`, an array or hash as a condition, `%h{$k}:exists`,
`for %h.keys` and `my @b = @a.map({ ... })`. With another thread pushing,
shifting or adding keys at the same moment, the program could die with
"range start index 51 out of range for slice of length 0" or crash. These
reads now take the lock, or a copy made under it.
