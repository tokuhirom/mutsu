# Assigning a list to an existing array variable or attribute is cheaper

`@x = <list>` on an untyped `my @x` or `@x is copy` parameter, and
`@!a = <list>` in a method that does not otherwise read `@!a`, now refill the
array directly instead of running every check the general assignment has. A
hot method's `for @!a.reverse -> $v { ... }` loop is compiled like
`for ^$n -> $i { ... }`.

Two more shapes the same benchmark spends its time in:

- Stores inside a `try` body keep their fast lanes. They used to give them up
  because `try` turns `use fatal` on, but a store never throws for a
  `Failure`; the call that returned it does.
- `for @!items.reverse -> $v` runs in the specialized method body over the
  array's element containers, so it also sees a store made while it runs.
