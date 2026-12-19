# Two small fixed costs off every `.map`

`.map` validated its callback by cloning it (a refcount round trip) only to look at its
kind; it now looks in place. `===` (`values_identical`), which the rw `.map` loop asks
for every element to see whether a call wrote the topic back, now answers True at once
for the same NaN-boxed word instead of descending into the structural comparison.

`@a.map(*.WHICH).join` drops from 49.4k to 48.6k instructions per iteration (#22833).
