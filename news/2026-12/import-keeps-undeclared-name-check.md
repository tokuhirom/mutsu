# An `import` no longer hides an undeclared name

After `import M` of a module the same program declares, an undeclared bareword
was its own name instead of an error: `module M { constant priv = 23 }; import
M; say priv` printed `priv`. What such a module exports is known, so the rest
of the program is checked as it is without the `import`: `priv`, a misspelt
routine call and an unknown type are reported before anything runs. A module
that fills its `EXPORT` stash itself is still left alone.
