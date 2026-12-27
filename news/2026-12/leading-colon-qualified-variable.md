# A missing `$::Pkg::x` is the Failure "No such symbol"

`$::y::z`, `@::y::z`, `%::y::z` and `&::y::z` are now looked up as
`$::("y::z")` is. A missing symbol was `(Any)`, and a store into it was lost;
it now gives the Failure that Rakudo gives, which throws when it is used or
stored into.

Two spellings of such a name were syntax errors or plain text: the pair
`:$::x`, whose key is `"::x"`, and `"@::x[]"` or `"%::Pkg::h<k>"` in a string.
