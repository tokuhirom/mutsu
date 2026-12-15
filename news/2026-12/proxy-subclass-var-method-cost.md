# A `.VAR` method call on a Proxy subclass costs less

`$p.VAR.is-set` on a `Proxy` subclass (AttrX::Mooish's `AttrProxy` asks
about eight such questions per lazy build) went from 29.0k to 25.3k
instructions per call (release, callgrind).

The shadow query that decides whether a program's declaration takes a call
from the built-in rows now classifies the `.VAR` object of a Proxy subclass
as an instance of that class, so its own method is found by the memoized
instance probe instead of the per-call built-in candidate ranking. The
attribute-cell dispatch that runs such a method, and the attribute-default
registration of every method call, now take the class and method as
interned symbols instead of re-interning their names (six interns per call).

The rest of the gap to #14855's goal is the full `CallMethod` probe chain
in front of the Proxy-subclass dispatch: the method-site inline cache only
admits plain instances.
