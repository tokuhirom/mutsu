# Bound attributes in clones, `is rw` methods with a body, and `:D` attributes of mixed-in roles

- A clone of an object whose attribute is bound (`$!x := $v`) has a container of its own with the type, `where` clause and default of `$v`. `$c.x = "q"` went by the declared type of the attribute. An attribute bound to a value stays without a container in the clone.
- `$o.m = 4` with `method m is rw { $!n++; $!x }` keeps what the method does to other attributes, passes its arguments and stops at its exception. The method ran, but the store put back the attributes from before the call.
- `role R { has Int:D $.x is rw = 1 }; my $o = 5 but R; $o.x = Nil` is refused, as for a class.
