# `%h.keys.sort.join(',')` and `for %h.kv -> $k, $v` in a method run compiled

A chain of list methods without a block (`.sort`, `.reverse`, `.unique`,
`.keys`, `.values`, `.kv`, `.List`) that ends in `.join`, `.sum`, `.elems`,
`.max` or `.min`, or fills an array, now runs in the method's compiled body. So
do `for` loops over `@l.sort`, `%h.values` and `%h.kv`. `[max]`, `[min]` and `[~]` join
`[+]` and `[*]` there.
