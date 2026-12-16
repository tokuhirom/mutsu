# A gathered itemized value refuses a store as a readonly item

`my $s = gather { take $(1, 2, 3) }; $s[0] = 99` now dies with
`Cannot assign to a readonly variable or a value` (X::AdHoc), as in Rakudo,
and `take $(1)` no longer lets the store through. A `take-rw` of a variable
stays writable (#22281).
