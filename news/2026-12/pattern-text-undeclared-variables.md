# Text used as a pattern may name only declared variables

`<$text>` now dies with `X::Undeclared` when the text names an array or hash
that does not exist. A `$x` or `@x` that is quoted, escaped or in a character
class is no longer taken for a variable. `<s=sym>` and `$<s>=<sym>` capture the
name of a `:sym<...>` candidate as `$<s>`.
