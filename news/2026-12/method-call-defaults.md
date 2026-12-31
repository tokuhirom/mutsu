# Defaults that call a method of the invocant are cheaper

A parameter default such as `:$type = self.package`, where the method is not a
plain accessor, now runs in the frame of the method being called instead of a
nested run of its own. An `is raw` parameter whose default gives a `Proxy` no
longer overflows the stack.
