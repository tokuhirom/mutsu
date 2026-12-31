# `$!` holds the exception a `CATCH` handled, wherever it was thrown

After a `try` whose `CATCH` handled an exception, `$!` was `Nil` if a called
routine had thrown it. The same held for a block without `try`, and after
`.resume`:

```raku
sub f { die "a" }
try { f(); CATCH { default { } } }
say $!.message;       # a (was Nil's)
```

The exception went to the `$!` of the routine that threw. It now goes to the
scope the `CATCH` stands in, and `f` keeps its own `$!`.

A later change made this hold as well where the exception was thrown below an
`EVAL`, a block that `.map`, `.sort` or a regex runs, a `gather`, an operator of
the program or a `Proxy`'s `FETCH`:

```raku
sub c {
    my @a = (1, 2).map({ die "x" if $_ == 1; $_ });
    say $!.message;   # x (was Nil's)
    CATCH { default { .resume } }
}
c
```
