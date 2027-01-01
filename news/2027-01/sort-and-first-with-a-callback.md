# `.sort(*.Int)` and `%h.keys.first({ ... })` on short lists are faster

`.sort` with a comparator, and `.first` with a matcher on the answer of a
call such as `%h.keys`, searched for the method in full on every call. That
cost more than the work itself on a list of a few elements. A call site now
remembers what answers it, as it already did for other list methods.
