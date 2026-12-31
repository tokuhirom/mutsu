# A mixed-in string answers `Cool`'s text methods; types and variables of one name

`3 but 'three'` has a `Str` of its own, and `Cool`'s text methods read it:

```raku
say (3 but 'three').chars;          # 5 (was 1)
say (3 but 'three').uc;             # THREE (was 3)
say ((1, 2) but 'pair').flip;       # riap (was 2 1)
say ('abc' but 'de').substr(1);     # bc (was e): a string reads itself
```

The methods by which a number answers itself keep what was mixed in:
`(5 but R).floor`, `(2.5 but R).abs`, `.succ`, `.pred`, `.narrow`, `.conj`.

A type and a scalar of one name no longer get in each other's way:

- `my $A = 1; EVAL 'my $A = 5'; say $A` says 1. The variable of the `EVAL`
  replaced the caller's one when its name began with a capital letter.
- After an `EVAL` that declares `my class Kind`, `Kind` is the program's class
  and not its variable `$Kind`.
- `my $Kind = 1; { my class Kind { }; $Kind = 5 }` keeps the 5.
