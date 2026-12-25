# A `react` or `supply` closes its sources however it ends

The `.on-close` callbacks of a source did not run when the `react` around it
died, when another `whenever` ended it with `done`, or when the source of a
`supply` block's only `whenever` quit. They run now (#23980).

A `react` whose body dies or returns after a `whenever` used to wait for that
source first, for ever if it was a live one:

```raku
react {
    whenever Supply.interval(1) { }
    die "no";       # never seen before; now X::React::Died
}
```

After `last` in a `whenever` of a `supply` block, the source is closed before
or after the `LAST` phasers as in Rakudo: after them when the block ends with
its only `whenever`, else before.
