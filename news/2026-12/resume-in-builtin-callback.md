# `.resume` continues a `map`/`grep`/`first` callback or an `EVAL`

A `die` inside a callback that a built-in runs (`map`, `grep`, `first`), or
inside `EVAL`'d code, now reaches the `CATCH` outside it at the throw site, as
on rakudo. So `.resume` continues the callback:

```raku
say (^5).grep({ die "x" if $_ == 2; True }); say "end";
CATCH { default { say "c"; .resume } }
# c / (0 1 2 3 4) / end
```

Before, mutsu ran such a callback in a nested VM run that hid the outer
handlers (ADR-0072). The exception unwound out of the whole call, and
`.resume` made the call yield `Any`. ParaSeq relies on this shape: it cues
each batch with a resuming `:catch`, so a `die` in a hypered `grep` never
finished its batch and `t/01-basic` hung (#19969).

ADR-19969 keeps the outer handlers registered in a nested run. Such a handler
runs with its own run's call frames swapped back in. Code that settles an
exception itself registers a catch marker, so no handler outside sees the raw
exception:

- a BEGIN or CHECK region, which turns it into `X::Comp::BeginTime`;
- a role body, which turns it into `X::Role::Instantiation`;
- multi-candidate matching, which decides after the scan whether a dying
  `where` escapes.
