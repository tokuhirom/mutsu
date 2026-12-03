# An assignment to the topic itemizes, as one to any scalar does

`$_ = (1, 2)` stores the list in the topic's Scalar, so in rakudo the list is itemized there, as it is in `my $x = (1, 2)`. mutsu stored the bare list, because the topic is exempt from scalar-store itemization (#20034):

```raku
$_ = (1, 2);
say $_.raku;       # $(1, 2), was (1, 2)
say ($_,).raku;    # ($(1, 2),)
```

The topic stays exempt where it has no Scalar of its own. A topic bound by `given`/`for` to a bare list holds that list (#12518), and a topic aliasing a whole container keeps writing back to it. So the store itemizes only a plain assignment (no `:=`) to a topic that currently holds a Scalar.
