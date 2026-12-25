# A closure does not keep the dynamic variables of the routine that made it

After `sub mk { my $*A = 7; return { $*A // "none" } }`, `mk()()` gave `7`: the
block still saw the variable of a routine that had returned. The same held for
the blocks of a `map`, `grep` or sequence that ran after the return. Such a block
now looks a dynamic variable up through its callers only; a `start` block still
sees the variables of where it was started. (#24147)

`@*A` and `%*A` also no longer give the value of a `$*A` when they do not exist.
