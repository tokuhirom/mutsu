# A cheaper `===` for the same value

`===` (`values_identical`), which the rw `.map` loop asks for every element to see
whether a call wrote the topic back, now answers True at once for the same NaN-boxed
word instead of descending into the structural comparison (#22833).
