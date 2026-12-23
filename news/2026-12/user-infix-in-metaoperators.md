# Metaoperators call a user's replacement of a built-in operator

With `sub infix:<*>($a, $b) { ... }` in scope, `[*]`, `Z*`, `X*` and `»*»`
still ran the built-in multiplication. They now call the user's routine, and
`[*]` also runs a wrapper put on `&infix:<*>` (#23247).
