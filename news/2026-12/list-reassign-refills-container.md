# Assigning a list to an existing array variable or attribute is cheaper

`@x = <list>` on an untyped `my @x` or `@x is copy` parameter, and
`@!a = <list>` in a method that does not otherwise read `@!a`, now refill the
array directly instead of running every check the general assignment has. A
hot method's `for @!a.reverse -> $v { ... }` loop is compiled like
`for ^$n -> $i { ... }`.
