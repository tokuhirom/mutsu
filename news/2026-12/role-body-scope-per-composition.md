# What a role's body declares belongs to each composition

The body of a role runs once for each type the role is composed into. Its
variables and subs are now those of that composition in more places (#24528):

- a `sub` nested in a role's method and taken as `&h` can be called from
  anywhere, and finds the subs and variables of the body;
- `1 but R` and `"x" but R` no longer share the body's variables;
- the default of an attribute (`has $.n = $q`) reads the `$q` around the role,
  not one of the routine that mixes the role in;
- the body of `role R[$t = 2]` sees `$t` when `R` is mixed in without
  arguments.
