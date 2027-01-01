# A lazy list as a subscript stores, deletes and reads

`@a[lazy 0..1] = 5, 6` and `my @i = lazy 0..1; @a[@i] = 5, 6` stored nothing or
died. The subscript is now read one index at a time, up to the first one that
names no element, as in Rakudo. This holds for stores, reads, `:exists` and
`:delete`, for nested elements and for an attribute behind an accessor. A key
subscript (`%h{lazy <a b>}`) reads all of its keys.

```raku
my @a = 1, 2, 3;
my @i = lazy 0..1;
@a[@i] = 5, 6;
say @a;            # [5 6 3]
say @a[lazy 2..9]; # (3)
```
