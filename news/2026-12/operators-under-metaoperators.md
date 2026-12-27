# Operators under metaoperators

A hyper operator now binds like the operator it is made of. Every hyper
operator used to bind at the level of `~`.

```raku
say 1 + [3, 4] »*» 2;      # 3 (was: 6)
```

Other forms that gave a wrong answer:

- `»R<=»`, `»R>=»`, `»R==»` and `»R!=»` compare; they were taken for
  assignments.
- `1 [!=] 2` is True, and `[?^]`, `[?|]` and `[?&]` answer a Bool.
- `unicmp` and `coll` work under `Z`, `X`, `R` and hyper.
- `NaN »+&» 3` and `Inf Zlcm 3` throw, as `NaN +& 3` does.
- `[\or]` of no values is empty.
- `».?m`, `».+m` and `».*m` go into nested lists, as `».m` does. A missing
  method gives `Nil` in a List and `Any` in an Array.
- `True ... 0.5` ends.
- A `by` block with an optional second parameter (`.max(-> $x, $y? { ... })`)
  computes a key; it was called to compare two elements.
- `7 +< 2 ** 40` throws; it used up the memory.
- `@a[Inf]` and `@a[NaN]` throw `X::Numeric::CannotConvert`. They read
  another element, or none.
