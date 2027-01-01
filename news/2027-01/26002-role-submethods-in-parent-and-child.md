# `BUILD` and `TWEAK` of a role set the attributes of the class that did the role

When a class and its parent both do a role with a private attribute, each has its own copy of it, but a `submethod BUILD`, `TWEAK` or `DESTROY` of the role used the parent's copy both times. Each class now runs it on its own copy, with its own role arguments and its own `::?CLASS`, as Rakudo does (#26002).
