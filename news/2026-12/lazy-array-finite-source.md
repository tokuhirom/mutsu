# A finite lazy source becomes an array's lazy tail too

ADR-19760 moved an infinite source assigned to an `@` array (`1..*`, an
endless sequence) into the array's own lazy tail. A finite lazy source
(`lazy gather { ... }`, `lazy 1..3`, a `.map` over one) still took the old
path: the variable held an array-context `LazyList`.

Now every lazy source becomes the array's tail. The array keeps its identity,
and it answers as a lazy `Array` until a read exhausts the source. From then
on it is eager, as in rakudo:

```raku
my @f = lazy 1..3;
for @f { }
say @f.is-lazy;   # False
say +@f;          # 3
```

These now behave as in rakudo:

- A store past the end (`@i[5] = 1`) reifies the source.
- `shift` and a bounded `splice` remove from the source and leave the rest
  lazy.
- A `for` loop that reads to the end leaves the array eager.

A handle that was packed while the tail was live still carries the `Lazy`
kind. Once the tail is exhausted, every view of that handle answers as a
plain `Array`. Without this, prefix `+` and the other kind-based readers kept
refusing an array that was already eager.
