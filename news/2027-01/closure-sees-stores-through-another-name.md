# A closure sees what is stored through another name

```raku
my $c = 1;
my $f = { $c ~ "a" };
my $z := $c;
$z = 7;
say $f();    # 7a, was 1a
```

The same holds for a variable handed out by a list (`($c, 1)[0] = 7`), a pair, a
capture, `.subst-mutate`, and for a variable of an `if` branch or a loop body
that a call writes.
