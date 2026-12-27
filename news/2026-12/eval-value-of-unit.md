# The value of an `EVAL` comes from its own text

`EVAL` of code that ends in a loop or a `use` returned the caller's `$_` when
there was one. It returns `Nil` now, as in Rakudo:

```raku
for 8 { say EVAL 'for 1 { }' }    # Nil, was 8
```

A `when` or `default` at the top of the text left the `given` or `for` around
the `EVAL` too. It ends the text now, and its value is the value of the `EVAL`:

```raku
given 8 {
    say EVAL 'when 8 { "a" }; "b"';   # a
    say "after";                      # was skipped
}
```

The value of such a clause no longer gets a "Useless use" warning.

An assertion that ends in an assignment (`<?{ $x = 0 }>`) goes by the assigned
value, not by `$_`.
