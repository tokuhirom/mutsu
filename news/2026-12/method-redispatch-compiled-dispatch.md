# Multi dispatcher and iterator-override re-dispatches use the compiled resolver

Calling the dispatcher that `^find_method` or `.can` returns for a multi method
(`my &m = Foo.^find_method('bar'); m($obj, 1)`) re-dispatches on its first argument. A
Positional subclass that overrides `iterator` answers `map`, `grep` and the other Iterable
methods from what that iterator yields. Both re-dispatches used to go by name through the
runtime dispatcher. They now go through the compiled method resolver, and the slow-path
ratchet drops by two. Part of #20195.
