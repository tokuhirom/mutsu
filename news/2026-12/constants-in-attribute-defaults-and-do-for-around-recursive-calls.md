# Attribute defaults read constants of the class, and `do for` keeps the values of recursive calls

- The default of an attribute reads a `my constant $D` of its class body again.
  Since #25799 `class A { my constant $D = 1; has $.t = $D }` initialized the
  attribute with `(Any)`, because the default looked for a package variable
  `$A::D` that a `my` never makes (#25951, `AWS::Session`).
- A `do for` inside a `when` collects what a recursive call in its body returns.
  When the callee's own `given` ended in a variable, the caller took its own
  variable of that name instead: the mark that names the variable knew the
  routine, not which call of it. It happened in programs that load a module or
  mention `succeed` (#25952, `GraphQL`).
