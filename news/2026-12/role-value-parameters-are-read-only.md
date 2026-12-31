# A role's value parameter is read-only in its methods

`role R[$k] { method m { $k = 3 } }` changed the parameter for the rest of the
call. It is now refused as a store to a routine's own parameter is; declare it
`is copy` to write to it (#25817).
