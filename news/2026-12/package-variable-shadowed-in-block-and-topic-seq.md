# A package routine called by value keeps to its package's variable

A package routine called through its value (`(&G::f)()`, `.map(&G::f)`) uses the
package's variable also when a nested block of the routine declares one of the same
name. Writes were lost and reads gave `Nil`.

`.=split('-')` and `$_ //= SEQ` in sink context leave the `Seq` they store in `$_` unread.
