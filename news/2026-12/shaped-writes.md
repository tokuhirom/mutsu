# Writes to elements a shaped array does not have are refused everywhere

`my @a[2]; @a[2]++` grew the array, and in a closure of a sub `@m[1;2] = 5` on a
`my @m[2;2]` was accepted and `@m[1;*] = 5, 6` was lost. They now fail or store as
in Rakudo (#23697).
