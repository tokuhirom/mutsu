# Operator calls name uninitialized operands

Warnings from calls such as `prefix:<->($v)` and `infix:<+>(1, $v)`
now name `$v`. The reverse metaoperator reports the names in evaluation
order, so `$v R- $w` warns about `$w` first. Hyper coercions such as
`@a>>.Str` also identify the missing slot when an array has a hole
(#23183).
