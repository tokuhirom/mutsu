# A supply block that ends with `done` closes an interval or a listening socket it reads

```raku
supply { whenever Supply.interval(1) { .say; done if $_ == 2 } }.tap;
```

told its tap that it was done, and went on running the `whenever` body for every
later tick. A `whenever` whose source goes on by itself (`Supply.interval`, a
listening `IO::Socket::Async`) is read by an act loop, and only `Tap.close` knew
of the loop: the ends that come from inside the block, a `done` or another
`whenever` that died, closed the block's other sources and left that one. The
socket went on accepting connections.

The act loop is now an upstream tap of the block like any other source, so every
end of the block closes it.

Test: `t/concurrency/supply/supply-block-done-closes-its-sources.t`.
