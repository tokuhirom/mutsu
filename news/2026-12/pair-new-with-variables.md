# `Pair.new($key, $value)` is quicker with variables

A `Pair` built from two variables shares the container of the second one, and
used to go through the general method call to do so. It now takes the short way
that a call with two constants already took.
