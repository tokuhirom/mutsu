# A routine can bind an outer variable back to the container it saved

`my $old := $*OUT; $*OUT := $capture; ...; $*OUT := $old` inside a routine left
`$*OUT` bound to `$capture`: `$old` was followed to the variable it was bound
from, not to the container it holds. The same went for lexical and `our`
variables and for arrays and hashes.
