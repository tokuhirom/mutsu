# Methods that read their own accessors stay fast in a class with a setter

In `$a + $b`, a write that evaluating `$b` makes to `$a` shows in the sum, so the
compiler asks an operand that a later one could write for its container. For
`self.w + self.h` that request appeared as soon as any method of the class wrote
`$!w`, and every fast way to run a small method declined it: `method twice() {
self.w + self.w }` became about five times slower when the class gained a setter.

A method that answers a plain value has no container to give, so the request
changes nothing for it. Now:

- a method that only computes from the object's attributes and accessors runs
  without a frame whether or not the request is there: nothing in such a body
  writes, so the value and the container read the same;
- a compiled body makes the call as usual, unless the method is `is rw` or
  `is raw`;
- a small method called by another one no longer gives up its frameless form when
  it had not run on that class by itself before.

`is rw` accessors, `is rw` methods and `return-rw` still show a later operand's
write, as in Rakudo.

Microseconds a call in a class with a setter, before, after, and Rakudo:

| body of the method | before | after | Rakudo |
|---|---|---|---|
| `return self.w + self.w` | 1.91 | 0.68 | 0.45 |
| `self.w == self.v` | 2.02 | 0.66 | 0.41 |
| `self.w * self.w + self.v` | 1.97 | 0.69 | 0.39 |
| `self.w min self.v` | 1.98 | 1.04 | 0.40 |
| `my $x = self.w + self.w; $x` | 1.99 | 1.19 | 0.41 |
| `(self.w, self.v)` | 2.22 | 1.31 | 0.58 |
| `$o.w + $o.v` | 2.21 | 1.34 | 0.53 |

A marked call of a method declared `is rw` or `is raw` looked its method up
again on every call. It now replays what its call site remembers, as an
unmarked call does.
