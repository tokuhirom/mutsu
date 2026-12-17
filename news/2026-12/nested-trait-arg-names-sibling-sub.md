# A nested routine's trait sees the routine declared beside it

Since a nested `sub`'s user traits run at BEGIN time (#22310), a trait
argument naming a routine declared next to it in the same body,
`sub libssh() { ... }; sub ssh_new() is native(&libssh) {*}` inside a sub,
evaluated to Nil: that routine only exists once the body is entered. The
BEGIN that runs the trait now declares a copy of such a sibling routine first,
so the trait gets the code object, as in Rakudo. SSH::LibSSH and
SSH::LibSSH::Tunnel load again (#22453, #22454).
