# `anon subset NAME of T where ...` parses as a term

An `anon`-scoped subset did not parse:

```raku
my %h = (day => (anon subset NumericDay of Int where * <= 31));
say %h<day>.^name;   # rakudo and now mutsu: NumericDay
```

The `anon` term now accepts `subset` after it and builds the same inline subset
term a bare `subset` does. The type keeps its name for `.^name`, but, as for an
`anon class NAME`, its declaration name carries a unique `\0<id>` suffix and
the parser does not record `NAME` as a type, so `NAME` stays undeclared.

Every Path::Router test file now matches rakudo (#20549).
