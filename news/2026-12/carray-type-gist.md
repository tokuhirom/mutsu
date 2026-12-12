# Short type names in CArray gist

`CArray[uint8].new(5).WHAT.gist` now renders as `(CArray[uint8])`. The default
gist for a composed type object uses the same short name as `.^shortname`,
including for nested type arguments. `.^name` and `.raku` retain the full name.
