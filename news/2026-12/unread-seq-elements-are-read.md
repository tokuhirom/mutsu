# A list with an unread Seq in it is read whole

```raku
sub three { (1..3).map({ $_ }) }
say [~] three, 5;          # 1 2 35; was 5
say (three, 5).Set.elems;  # 4; was 1
say ((gather { take 1; take 2 }), 5).sum;   # 7; was 5
```

A `.map`, a `.grep` or a `gather` that nothing had read yet counted as an
empty list when it was an operand of `[~]`, `[+]`, `[max]` or `X~`, or an
element of a list that `.sort`, `.min`, `.max`, `.sum`, `.Set`, `.Bag`,
`.Hash`, `.fmt`, `.tree` or `.deepmap` looked at. It is now read first
(#24831).
