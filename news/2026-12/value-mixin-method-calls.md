# Method calls on a value with a role mixed in are remembered

- A native value with a role mixed in (`5 but R`) has no class of its own, so
  every method call on it searched the roles by name again: 2 to 7 µs for a
  method that returns a constant or an attribute.
- What such a call answers is now decided once for the role and the method:
  a public attribute's accessor, a short method body, a method that works on
  its own variables, attributes and arguments, and simple built-in methods of
  the value itself (`.chars`, `.uc`, `.elems`). On a release-like build an accessor
  went from 2.8 to 0.45 µs, a constant from 8.2 to 0.44, a method with an
  argument from 7.0 to 1.8 and `.chars` from 2.2 to 0.68.
- Values with several roles, multi methods, wrapped methods, `callsame` and
  roles whose methods use the variables of the role body keep the full search.
