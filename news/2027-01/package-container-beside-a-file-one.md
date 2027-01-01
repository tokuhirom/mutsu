# An array of a `module { }` beside one of its file

With `my @a` in a module file and another `my @a` (or `our @a`) in a
`module In { }` of that file, `@a[0, 1] = 8, 9`, `@a.pop` or `@a[2][1] = 5` in a
sub of `In` changed the array of the file, or the program's, and not the one of
`In` that the same sub reads. v2.0.0 and v2.1.0 are affected.
