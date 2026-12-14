# Truth tests on objects are cheaper

`if $obj`, `!$obj`, `?$obj` and the other truth tests on an instance of a user
class are cheaper now.

- **A class with no `Bool` method.** Every test used to run the full method
  resolution for `Bool`, only to find nothing. The test now asks a memoized
  per-class probe and answers definedness directly. It costs about 2,100
  instructions instead of 4,750.
- **A class that declares `Bool`.** The method used to run through the general
  method entry, which resolved it a second time. It now runs through the
  receiver's method-call plan, the way an explicit `$obj.Bool` call does. A
  test costs about 10,900 instructions instead of 20,000, which is the same as
  the explicit call.

Text::CSV checks each new field with `!($f = CSV::Field.new)`, and
`CSV::Field` declares `Bool`. Its `getline` costs about 3% fewer instructions
per row.
