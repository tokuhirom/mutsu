# Methods called on `@!` and `%!` attributes take the short path

`@!list.join(',')`, `@!list.head(2)`, `%!hash.keys` and other built-in methods
that only read the attribute cost several times what the same call on a `my`
variable costs, and pushed the method that made them out of its compiled body.
`@!list.pop` and `@!list.shift` did the latter too. They now take the variable's path, and stay in the compiled body.
