# The Code family's `.^roles` lists Callable

`Code` composes `Callable`, and every type of the family reaches it through its MRO. mutsu answered `()` for `Sub.^roles`, `Block.^roles`, `Routine.^roles` and the rest, so a role-mixed routine's roles left out `Callable` (#20032):

```raku
role R {}
say Sub.^roles;                # ((Callable)), was ()
say (sub {} but R).^roles;     # ((R) (Callable)), was ((R))
say Sub.^roles(:local);        # () -- Code composes it, not Sub
```

The catalog already recorded `Callable` for the family. `.^roles` consults the catalog's roles only for an allow-list of types, and walked only the type's own name when the class registry had no entry for it. `Code` is now on the list. A registry-less `Code`-family type walks the catalog's MRO, which reaches `Code`.

rakudo grows the list a later `.^roles` reads when a `:!transitive` call comes first (`Block.^roles(:!transitive); Routine.^roles` is `((Callable) (Callable))`). That artefact is not copied (`docs/rakudo-divergences.md` C8).
