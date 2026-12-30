# Method calls on a value with a role mixed in are remembered

- A native value with a role mixed in (`5 but R`) has no class of its own, so
  every method call on it searched the roles by name again: 2 to 7 µs for a
  method that returns a constant or an attribute.
- What such a call answers is now decided once for the role and the method:
  a public attribute's accessor, a short method body, a method that works on
  its own variables, attributes and arguments, and simple built-in methods of
  the value itself (`.chars`, `.abs`, `.elems`).
- Values with several roles, multi methods, wrapped methods, `callsame` and
  roles whose methods use the variables of the role body keep the full search.
