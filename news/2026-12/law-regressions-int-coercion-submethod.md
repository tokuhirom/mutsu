# Fraction characters, type objects of a coercion type, and `my submethod`

- Only the vulgar fractions (`½`, `⅞`) are numbers as a string. `.Int` of
  another character with a fraction for its value, such as U+0F2A, fails with
  X::Str::Numeric again.
- A type object that already is of a coercion type's target type is passed as it
  is: `Kid(Co)` given `Kid` made a `Kid.new`.
- Two `my` or `our` methods or submethods of one name in a class are
  X::Redeclaration, now also outside an `EVAL` (#23677).
