# `%$pair<k> = v` stores into a temporary

Storing an element through a coercion of a value that is not an aggregate,
such as `%$pair<value> = ...` on a `Pair`, died with
`X::Assignment::RO: cannot assign through .hash on non-instance`. As in rakudo,
the store now goes into the temporary Hash that the coercion builds, and the
Pair is unchanged. Coro::Simple's tree walker test does this.
