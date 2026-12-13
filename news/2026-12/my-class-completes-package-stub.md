# A `my class` or `my role` completes a package stub

Build::Graph stubs `class File { ... }` and `role Variable { ... }` inside
`unit class Build::Graph`, refers to them (`trusts File;`,
`has Variable %!variables;`), and defines them later as `my class File` and
`my role Variable`. rakudo treats each definition as the completion of the
stub, because the stub is installed in the lexical scope as well as the
package. mutsu stored the `my` definition under a separate lexical name. So
the stub stayed unfinished ("The following packages were stubbed but not
defined"), the trust named a different class, and outside code that reached
`Build::Graph::Plugin` got the empty stub (#21778).

A `my class` or `my role` now completes a package-scoped stub of the same
name in the same package. A type position between the stub and the
definition, such as `has Variable %!variables`, also names the package's
stubbed type. Before, it named the core `Variable`, because a later
`my Variable` declaration pins a type position written ahead of it to the
core type.
