# Subsets, attribute constraints and suggestions show what Rakudo shows

- `my subset Foo of Int; Foo.new` names `Foo` in its refusal, and `Foo.bless`
  is refused too.
- `has Int $.x where * > 3` has an anonymous subset of `Int` as its type, and
  `.constraint_list` of a parameter holds the WhateverCode as it was written.
- A closure or a subset predicate in a class body sees later assignments to the
  outer variables it names.
- A `#|` comment with nothing after it warns about the missing declarand.
- "Did you mean" knows the methods of built-in types such as `Supply`.
