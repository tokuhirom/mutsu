# Comparing an array that contains itself no longer crashes

`my @a = 1, 2; @a[0] = @a; @a cmp @a` ran the process off its native stack.
`cmp`, `before`, `.sort`, `.min`, `~~`, `.deepmap`, the hyper operators and
`.flat(:hammer)` of such a value now raise the catchable "Too deep recursion",
as the renderers and deep calls do.
