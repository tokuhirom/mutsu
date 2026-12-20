# A definite-typed proto no longer matches its signature on every call

A trivial proto whose every constraint is definite (`proto sub chebyshev(UInt:D $k, $x, :$type,
:$method) {*}`) lets a candidate through even when its own signature does not match, so the match
only mattered when it could die. It still ran on every call, costing about as much as resolving the
candidate. When the proto's signature runs no code (no `where`, sub-signature, default, user subset
or coercion type), the match is now skipped; a proto with any of those is matched as before.
