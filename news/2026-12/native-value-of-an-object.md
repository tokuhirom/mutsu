# Native slots take the native value an object boxes

A native variable, attribute, parameter (default values, `where` clauses,
sub-signatures and `for` loops included) or the elements of a native array
unbox an object given to them: `my int $i = $obj` stores what the
`is box_target` attribute of `$obj` holds, and the address of a `Pointer` or
another object of the `CPointer` representation. They were refused with
"This type cannot unbox to a native integer". A multi candidate still does not
unbox an argument to match it.

#25140
