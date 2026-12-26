# `*@x` tells an accessor's container from a method's result

An element of `*@x` is bare, and cannot be written, when no argument of the
call came in a container. `f($c.a)`, `f($c.m)` and `f(@a.max)` always got
elements in containers, as did a loop's `\y` over a list of values and a
constant that is a type object. Now only an `is rw` accessor or method and an
element of an Array bring one, as in Rakudo.

An `is rw` parameter also takes `$c.a` after a slip or a named argument
(`f(|(1,), $c.a)`), which used to be refused as a value without a container.
