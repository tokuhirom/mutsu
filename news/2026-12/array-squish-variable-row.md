# `.squish` on an `@` variable is `Any.squish`'s row

`@a.squish` and `@a .= squish` on an array variable were answered by a
by-name arm of the mutating method dispatch that also wrote the result back by
hand. `Any.squish`'s row already answers every receiver and `.=` stores the
result, so the arm is gone (ADR-11276 §9.243). Behaviour is unchanged.
