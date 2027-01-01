# Blocks of list methods store into the elements of the array

The block of `.sort`, `.min`, `.max`, `.minmax`, `.unique`, `.squish`,
`.repeated`, `.toggle`, `.classify` and `.categorize` now gets the element's
own container when it may store into it, as in Rakudo:

```raku
my @a = 3, 1, 2;
@a.classify({ $_++ });
say @a;   # [4 2 3], was [3 1 2]
```

A block of `.map`, `.grep` or `.first` that changes the array by its name
sees the change in `$_`, and a store made in a `.grep` block is no longer lost:

```raku
my @a = 1, 2, 3;
say @a.grep({ @a[2] = 0; $_ });   # (1 2), was (1 2 3)
say @a;                           # [1 2 0], was [1 2 3]
```
