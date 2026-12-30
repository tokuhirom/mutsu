# `$o.new(...)` is as fast as `Class.new(...)`

Calling `.new` on an object (also `self.new` in a method) walked the whole
method lookup each time. It now takes the short path of `Class.new(...)` when
the class has no `new` of its own.
