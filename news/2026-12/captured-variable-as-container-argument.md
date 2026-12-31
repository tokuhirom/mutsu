# A closure's variable stays itself when passed to `\h` or `is raw`

A closure that passes a captured variable to a parameter that takes the
container (`\h`, `is raw`, `|c`, `*@a is raw`, `+a`) now hands over that very
container. Before, the write came back by name, and a routine that called the
closure and had a parameter of the same name lost its value:

```raku
sub f(\h) { h = 5 }
sub r($n, &c) { c(); $n }
my $n = 1;
say r('x', { f($n) }), ' ', $n;   # x 5, was 5 5
```

A captured `is copy` or `is rw` parameter also stays writable when the caller's
parameter of that name is read-only (#25873).
