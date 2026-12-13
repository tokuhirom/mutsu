# An attribute bound by a natively typed parameter can be assigned afterwards

A natively typed parameter (`int $x`) is read-only, and assigning it is a
compile-time `X::Assignment::RO::Comp`. mutsu applied that check to a
parameter that binds an attribute too (`submethod BUILD(uint32 :$!mode)`),
so a later `$!mode = 5` in the body died, although the parameter binds the
attribute itself and the attribute is assignable. LibGit2's
`Git::Repository::InitOptions` does this, so `Git::Init` did not load
(#21784).

The read-only check now skips `:$!attr` and `:$.attr` parameters.
