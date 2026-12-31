# `done` in a routine a `whenever` calls ends the supply block for every source

```raku
sub finish { done }
supply { whenever Supply.interval(0.1) { emit $_; finish if $_ == 2 } }.tap(done => { say 'done' });
```

never said `done` and just stopped: a `done` that is not written in the block
itself reached the loop that reads the interval, which ended without ending the
block. The same `done` in a `QUIT` phaser was lost too. Both now end the block,
as they did for the other sources and for `LAST`.

Test: `t/concurrency/supply/supply-done-from-routine-ends-block.t`.
