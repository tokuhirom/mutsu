# Regexes and more built-ins read the `.map` results in a list

```raku
my @a = 1, 2;
my @x = [@a.map(* * 2),];
say "2 4" ~~ /@x/;               # 「2 4」, was Nil
```

A regex that interpolates a list or a `Seq` runs a `.map` or `.grep` in it that
nothing has read yet. So do `.subst` and `.trans` with a block, `cmp` and `max`
with a string, the keys of a hash, `classify`, `Str()` parameters, the reason of
a broken `Promise` and the variables given to a process: they took such an
element for an empty string.
