# Regex code reads sigilless names, and an attribute's `where` runs once

- The code of a pattern reads a sigilless name as the term it is: `token x(\e) { ab { say e } }`, `/:my \dd = 6; ab <?{ dd == 6 }>/` and `/a $(e)/` read Euler's number or the routine `dd`, or did not compile.
- `:my \x` in a pattern no longer writes an `\x` of an enclosing scope.
- A `state` or `constant` in an inner block, an `if` or a `given` of regex code, or of a `map` or `grep` block, no longer writes the enclosing variable of its name.
- A `where` clause, of an attribute or of the `subset` it is declared with, runs once for each value the attribute is given. A constructor ran it two to four times.
