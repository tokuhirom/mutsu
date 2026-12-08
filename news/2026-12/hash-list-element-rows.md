# Hash list methods use method rows

`Hash.list` and `Hash.List` now expose mutable element cells through the
inherited `Map` method-table rows. The VM's separate name check for these
methods is gone. Immutable Maps and hashes with bare values keep their
bare-value behavior.
