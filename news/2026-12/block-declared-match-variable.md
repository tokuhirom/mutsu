### `my $/` in a block leaves the outer `$/` alone

```raku
sub f { "bar" ~~ /bar/; { my $/; "foo" ~~ /foo/ }; say $/ }
f;      # ｢bar｣, was Nil
```
