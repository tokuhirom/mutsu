# A sigilless argument relayed between a module's own subs keeps its container

A module's sub can hand its sigilless parameter `\c` on to another sub of the
same module, and a write by that inner sub now reaches the caller's variable
(#19897). Before, mutsu died with "Cannot modify an immutable Int", or lost
the write silently. The same relay written in a script already worked.

Three gaps caused it:

- **Stripped argument:** the argument of a compunit-private routine was
  reduced to its plain value before the call.
- **Cell not published:** the caller's shared cell for the parameter was made
  visible to the binder only for `is rw`/`is raw` parameters, not for an
  implicitly raw sigilless one.
- **Stale read-only mark:** a sigilless parameter bound to its caller's
  container kept a read-only mark set by an earlier branch.

This was the only failing file of the Crane distribution, `t/set.rakutest`,
whose `Crane.set` forwards one `\container` through a class method and a
class-scoped sub.
