# `@a[$i++].x = 5` evaluates its subscript once

An assignment to an attribute of the object in an element (`@nodes[$i].active =
False`, `%h{$k}.x = 5`) evaluated the subscript a second time to store the same
object back, so `$i++` counted twice and the object landed in the next element
too. The element is now stored only when the method left another value there.
Such assignments are also several times faster, and so are stores into an array
of an enclosing routine from a nested `my sub` (`@next[$p] = $n`).
