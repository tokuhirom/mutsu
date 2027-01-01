# Attributes of one name in a parent and a child stay apart

When a parent and a child compose the same role, a closure made by the role's
method writes the copy of the class it was made for, also when a method of the
child calls it. The container that an `is rw` accessor hands out has the type of
the attribute it belongs to, not that of the parent's attribute of the same
name (#25973).
