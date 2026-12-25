# The short name of a package's type stays in the package

`module M { class O { } }; say O` printed `O`: the compile-time checks took the
short name of a type declared in a package's body as known in the whole unit,
and the unknown word then became a string. It is now refused before the program
runs, as in Rakudo:

```
===SORRY!=== Error while compiling
Undeclared routine:
    O used at line 1
```

The same goes for roles, enums, subsets and nested packages, and for a type
that an `import` of the package does not bring in. `M::O` is the way to name it
from outside (#24174).
