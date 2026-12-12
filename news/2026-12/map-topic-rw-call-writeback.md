# A `.map` block passing `$_` to an `is rw` parameter writes the element

A `.map` block whose body only passed its topic to a routine's `is rw`,
`is raw` or sigilless parameter lost the callee's write:

```raku
sub r($x is rw) { $x = 9 }
my @a = 1, 2;
@a.map({ r($_) }).eager;
say @a;   # [9 9] (was [1 2])
```

The callee's rw writeback re-seats the block's `_` by name, but the rw map
loop only copied back writes that went through its `$_` assignment mirror.
The loop now also copies the block's `_` back to the source element when the
body re-seated it (#20826).
