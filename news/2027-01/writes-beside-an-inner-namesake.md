# A write goes to the variable its name means

When an inner block declares a variable of the same name as one around the routine, a write outside that block was lost or went to the wrong one, mostly in an `our sub` (#26073):

```raku
module M {
    my $n = 1;
    our sub f { do { my $n = 5; (1,).map({ try { $n } }).eager }; $n .= succ; $n }
}
say M::f(), M::f();   # 23, was 22
```

The blocks of `.map`, `.grep`, `.first` and `.sort`, and closures in closures, now also read and write the inner variable when they stand in the inner block.
