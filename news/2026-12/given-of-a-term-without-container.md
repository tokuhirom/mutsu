# `.VAR` in `given v` answers the value when `v` has no container

A sigilless parameter of a pointy block that is bound to a plain value has no
`Scalar` around it, and neither has the topic of `given v`:

```raku
my @l := (1, 2, 3, 4);
say @l.map(-> $k, \v { .VAR.^name given v });   # (Int Int)
```

Inside a callback such as `.map`, `.grep` or a called block, mutsu answered
`Scalar`. This broke `WriteOnceHash`.
