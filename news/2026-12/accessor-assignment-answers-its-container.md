# An assignment through an accessor answers the attribute, whatever holds the object

`($o.x = 4)++` stepped the attribute, but `(@a[0].x = 4)++` died: only an object in a plain variable worked. An assignment through a method now answers the container it stored into for every invocant: an element, a call, `self`, a name in a string (`$o."$name"()`), and `.?x`. It can be stepped, bound, assigned again, passed to an `is rw` parameter, and used as the topic of `given`, `with` and `for`.

The method also runs once. `($o.x = 4)++` used to call a method `x` written by hand a second time to find the container, and `my $r := ($o.x = 4)` bound the value for such a method.

An element that a method changes is stepped where it is, too: `(@a.ASSIGN-POS(0, 5) = 7)++` leaves 8, not 6.
