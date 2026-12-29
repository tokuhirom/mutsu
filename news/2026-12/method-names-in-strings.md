# `$obj."$name"()` takes the short way of a plain call

A method called by a name in a string went through every special case of a
method call before it ran. It now asks the same front as `$obj.name()` first.
