# Repeated qualified method calls replay their resolution

A qualified method call on an object, such as `self.A::m($x)` or
`$o.Parent::m`, used to take the full slow dispatch on every call. That meant
the method-call probe chain, then remapping the qualifier, cloning the
receiver's MRO, checking composed roles, scanning the qualifier's public
attributes and resolving the method again.

The slow dispatch now records what it resolved. It does this only when the
answer depends on nothing but the receiver's class, the qualified name and
the class registry: a class qualifier named as written, and an ordinary
compiled `only` method that is not wrapped. The next call from a site with
the same receiver class replays that answer at the call site. The replay
still runs the qualifier's dispatch frame, so `callsame` follows the
qualifier's chain. It re-checks the lexical meaning of the qualifier, so
another scope's lexical class of the same name is not confused with it.

In a loop, `self.A::m($x)` drops from about 55k to 26k instructions per
call.
