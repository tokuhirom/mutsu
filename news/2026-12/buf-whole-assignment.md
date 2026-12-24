# Assigning to a `buf8` variable stores into the Buf

`my @c is buf8 = 1, 2; @c = 3, 4` replaces the elements of the Buf in place, so
another name for it sees them, and an assignment in a closure or a routine is no
longer lost. `Buf.STORE` can be called.
