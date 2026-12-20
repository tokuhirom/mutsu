# `&name` parameters of an inline `.map` block are read through a slot, and type-checked

An inline `.map` loop gives plain `$name` parameters hidden local slots
(#22907). `&name` parameters now get them too, so a call such as
`@basis.kv.map(-> $index, &basis-function { ... basis-function($x) })` reads
the callable from its slot instead of resolving `&basis-function` by name in
the environment on every element.

Binding such a parameter now also enforces its implicit `Callable`
constraint, as rakudo does: `(1, 2).map(-> $i, &f { $i })` dies with
"Type check failed in binding to parameter '&f'; expected Callable but got
Int (2)" instead of silently binding the number.

Measured on Math::QuantileRegression's evaluation of a fitted basis (Anton's
Quantile benchmark).
