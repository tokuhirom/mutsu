# A natively typed attribute parameter stays assignable

`submethod BUILD(uint32 :$!mode) { $!mode = 5 }` died at compile time with
"Cannot assign to readonly variable $!mode": the check that keeps a native
parameter (`int $x`) read-only also caught attribute-binding parameters,
which bind the attribute itself (LibGit2, #21784).
