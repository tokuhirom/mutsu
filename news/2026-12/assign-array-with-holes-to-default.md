# A hole is not copied as the default of the target

`@d = @a`, where `@a` has a deleted element and `@d` is declared `is
default(7)`, gave `@d` a `7` there. The copy holds what the element reads as in
`@a`.
