# Seq consumption is a row flag

Whether a method consumes a `Seq` receiver used to be a list of 47 method names
(`seq_method_consumes`) beside the method table. ADR-21132 slice 3 moves it into the
rows: every row a `Seq` resolves a consuming method to, on `Seq` itself or on `Any`
(`map`, `head`, `sum`, `Set`, ...), carries `RowFlags::CONSUMES`, and the consumption
step asks `method_table::seq_consumes`, which walks `Seq`'s MRO to the first owner
declaring the name and reads its rows' flag. The name list is gone.

Unit tests check that all rows of a name agree on the flag and that no flagged row is
shadowed by an earlier owner. A new TAP test calls every flagged method twice on a
`Seq` and checks for `X::Seq::Consumed`, and checks that a cached `Seq` answers twice,
matching raku.
