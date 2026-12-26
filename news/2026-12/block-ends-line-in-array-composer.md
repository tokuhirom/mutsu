# A `}` at the end of a line ends an element's statement inside `[ ]`

```raku
my @tables = [
    name => { type => 'text' }
    size => { type => 'int' }
];
```

was refused with "Two terms in a row". Like anywhere else in Raku, a block or
hash that closes at the end of a line ends its statement, so the next line is
another statement of the array composer and its value another element.
