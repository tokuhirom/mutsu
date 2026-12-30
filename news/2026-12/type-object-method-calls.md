# Method calls on type objects take the call site's shortcut

`P.m`, and `self.m` inside a method called on a type object, looked the method
up from the start at every call. The call site now remembers the answer for a
type object as it does for an instance, also for the type object of a role.
`:U`/`:D` candidates, `.wrap`, `augment` and `^add_method` are still seen: each
of them drops what the site remembers (#17228).
