# The variables of a nested package are found by its short name

- In `unit module Foo; module In { our $v = 3; our constant Z = 9 }`, `$In::v`
  and `In::Z` are the variable and the constant of `Foo::In`. They read
  `(Any)`, and an assignment to `$In::v` made a separate variable (#24694).
- The same holds in `module Foo { ... }`, for an assignment in a sub of the
  module and for a constant.
