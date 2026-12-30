# `.flat` of a list that holds an endless list

`(0, (1..Inf).map({ $_ })).flat.head(4)` answers `(0 1 2 3)`; it was `(0)`. An endless list among the elements (`1..Inf`, `(1..Inf).list`, `1 xx *`, a lazy list, also nested) is read as the answer is read, instead of up to 1,000,000 elements at the call (#25731).
