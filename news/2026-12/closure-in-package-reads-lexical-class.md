# Code in a package names the package's own `my class`

When the unit declared a `my class A` and a module or a sub declared another one, the wrong class
was used (ADR-23781):

- a closure or sub in `module M { my class A { ... } ... }` named the unit's `A`;
- so did every use in a sub of a module that declared its own `my class A`, where
  `my A $x .= new` failed its type check;
- a closure that left the sub which declared the class named the unit's `A` when it was called.
