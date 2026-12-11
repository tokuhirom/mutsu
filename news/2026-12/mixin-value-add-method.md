# `.^add_method` works on a value mixin

`my $s = "x" but R; $s.^add_method("bar", method { 2 })` died with "add_method
target must be a type object". rakudo installs the method on the mixin's
anonymous class, the `.WHAT` of the value. A value mixin has no registered class
in mutsu: its type is the composition node that every value of that composition
shares. The node now keeps a table of added methods, behind its own lock like
the `.^set_name` name. A method call on the mixin and `.can` find them first,
and the cycle collector traces them.

Colorizable, whose role adds a method per color with `self.^add_method` on the
string it is mixed into, now runs (#20956).
