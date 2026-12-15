# Assigning through a deferral to a generated `is rw` accessor

Two ways of reaching a generated `is rw` accessor through `callsame` refused
an assignment that Rakudo accepts:

- a subclass `method v() is rw { callsame }` overriding the accessor
  (`$obj.v = 4` died with "does not expose an assignable attribute", #22266);
- a pointy-block wrapper, `W.^lookup('v').wrap(-> | { callsame })`
  (`$obj.v = 5` died with "Cannot modify an immutable Int", #22267).

In both cases the deferral now hands the attribute's Scalar back to the
assignment. A non-rw method or a `sub` wrapper without `is rw` still refuses.
