# Limits, ranges and amounts among the arguments of strings and dates

- `"123".subst("", "-", :g)` gives `1-2-3`: the empty needle stands between the
  characters.
- `.split` takes a range or a `Seq` of splitters (`"a1b2".split(1..2)`), and
  `.split("")` and `.comb("\n")` treat `"\r\n"` as the one character it is.
- `"abcdef".substr(1..3, 2)` starts at the count of the range (`de`), and what a
  block given to `.substr` answers is read as a number.
- `.lines(*-2)` and `.words(*-2)` leave out the last two; they died with "No such
  method". A limit that is no number is refused by `.split`, `.comb`, `.lines` and
  `.words`.
- `.indices`, `.starts-with` and `.ends-with` refuse a regex.
- `$date.earlier(:months("2"))` works, `.later(:days("x"))` and
  `.later(:days(Inf))` on a `DateTime` throw a proper error, and `:Day` is no
  longer taken for `:day`.
- `$datetime * 1` and the other operators give a `Num`; `-$datetime` gave 0.
