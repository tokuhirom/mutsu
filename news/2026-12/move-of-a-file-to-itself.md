# `move` of a file to itself keeps the file

`move "f", "d/../f"`, or through a linked directory, leaves the file as it is.
Rakudo copies the file onto itself and then deletes it
(`docs/rakudo-divergences.md`, C30).
