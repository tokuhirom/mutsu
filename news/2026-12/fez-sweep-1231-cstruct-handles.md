# A method that `handles` reaches reads the present fields of a CStruct

A `handles` on a method (`method List handles <Array> { ($!top, $!right) }`) in
a class with `is repr('CStruct')` read the fields as they were when the object
was made: the replayed call plan skipped the step that reads them out of native
memory. CSS::Properties' boxes answered their inner box for the padding, border
and margin (#25699).

The rest of the change:

- `nqp::clone_nd` of an attribute's container keeps the name of the attribute,
  so a refused store reads "Type check failed in assignment to $!bar", as
  AttrX::Mooish's tests expect (#25560).
- `try my Str() $e = Int` converts its value again.
- The methods of a Supply hand on their elements in a container, or without
  one, as rakudo does: `.skip`, `.wait`, `.Promise` and `.zip-latest` take the
  container off, `.max` and `.zip` put the value into one, and
  `Supply.from-list` of a hyper or race sequence reads it like an array.
