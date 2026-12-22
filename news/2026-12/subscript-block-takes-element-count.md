# A block subscript gets the element count as its topic

`@a[{ $_ - 1 }]` calls the block with the number of elements in `$_`, as Rakudo does; the topic used to be the outer one. A bracket written directly against its operand is always a subscript, so `@a[(1)]=5` and `@a[{ $_ - 1 }]="z"` parse without a space before the `=`.
