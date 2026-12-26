# Undeclared routines are refused in units with `use v6.d` or `use Test`

A call of a routine that is declared nowhere stops the program before it runs. One `use v6.d`, `use Test`, `need Test`, `no strict` or `use experimental :pack` at the top used to switch this check off for the whole unit, and the program stopped in the middle, or not at all. These units are now checked like any other.

A few names that the check did not know are known now: the keys of an enum with a computed value list (`enum E (<a b> Z=> 3..*)`), the enum keys of a loaded module, and a class under a `for` modifier.
