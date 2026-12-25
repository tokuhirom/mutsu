# A lazy `gather` keeps the dynamic variables it declares

`lazy gather { my $*A = 3; take 0; take $*A }` gave the `$*A` of the code that
pulled the second element, when that code had one, and a `push` to such an array
changed the puller's. The body's own variable now stays in force. A dynamic
variable that only an earlier puller had is no longer seen by the next one.
(#24141)
