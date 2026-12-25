### Complex numbers and strings as counts and positions

- A `Complex` without an imaginary part works as a subscript, a repeat count
  and the count of `.head`, `.pick`, `.substr`, `.base` and similar methods. One with an
  imaginary part is refused, where it used to be read as 0 (#23961).
- `.head("2")`, `.head(True)`, `.rotor("2" => "1")` and `my @a["2"]` read the
  count from the string or the `Bool`.
