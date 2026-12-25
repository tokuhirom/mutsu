# Wrong type arguments, unmet role requirements and broken string subscripts are refused

- `Int[]`, `Nil[0]` and `sub f { Int[0] }` are refused before the program
  runs, as in Rakudo ("Int cannot be parameterized"); `Int[]` was accepted and
  the others failed only when reached. `Int<>` still is the type.
- `sub f { Int }; f[0]` reads item 0 of what `f` answers. It died with "Int
  cannot be parameterized".
- A role's `multi method m(Int $x) { ... }` must be implemented by the class or
  by another role of the same composition. `3 but R` accepted the role, and an
  inherited method, an accessor or a delegation was taken for one.
- What the composition of a class refuses does `X::Comp` and is reported as a
  compile error; an attribute that a role and its class both declare is
  `X::Role::Attribute::Exists`.
- `"$a[+]"`, `"$a[1"`, `"%h{+}"` and `"$s.'uc x"` are compile errors. They were
  read as text or failed later on a conversion (#23190).
