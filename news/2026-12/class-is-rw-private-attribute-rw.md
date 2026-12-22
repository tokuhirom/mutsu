# `is rw` on a class marks its private attributes rw too

`class C is rw { has $!z }` (and the same on a role) now reports
`.rw` True for the private attribute, as Rakudo does: the trait marks every
attribute, and only accessor generation depends on `$.`. An attribute with
`is readonly` still reports False (#22518).
