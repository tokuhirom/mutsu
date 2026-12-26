# Hyper operators on hash elements, `[&&]`, and list copies in methods are faster

- A numeric hyper operator with an itemized operand, such as `%h<min> <<+>> @b`,
  takes the same loop as one between two arrays.
- `[&&] @list` no longer looks for a routine named `&` each time.
- `@!attr.clone` runs inside a compiled method body.
- `@a>>.WHICH.join('|')`, a common way to make a cache key, reads the identity
  texts directly.
