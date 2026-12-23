# Reversed operators in list assignment metaoperators

`XR-=`, `ZR-=` and `»R-=«` now assign to the operands on the right, with the
operator's own operands swapped, as in rakudo (#23296):

```raku
my @a = 1, 2;
10 XR-= @a;
say @a;                 # [-9 -8]
```

`X[+]=` and `Z[+]=` are accepted as spellings of `X+=` and `Z+=`, `XR==` and
`XR<=` are comparisons again, and all of these forms have a RakuAST view.
