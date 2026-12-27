# Hyper assignments store into the elements

`$a>>.=succ` and `$a >>+=>> 1` now assign each element, as rakudo does,
instead of putting a new array into the variable. Another holder of the array
or hash sees the new values, elements bound with `:=` stay bound, and the
values of a `List` or a `Range` are refused. A plain `@a>>.method` call no
longer replaces nested arrays and hashes by copies.
