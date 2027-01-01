# A topic handed to a routine that writes into it

`$_` of a `.grep` block, or of a `given $_` inside a `.map` block, now reaches a
routine such as `sub inc(\x) { x++ }` as the element itself:

```raku
sub inc(\x) { x++ }
my @a = 1, 2;
@a.grep({ inc($_); True }).eager;
say @a;    # [2 3]
```

After `$_ := $g` in the block of a `for`, `.map` or `.grep`, a write to `$_`, or a
routine called with it, changes `$g`. It used to change the element of the array,
or to die because the value was read-only.
