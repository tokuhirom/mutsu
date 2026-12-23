# Calls of an imported `multi` remember their dispatch plan

A call of a `multi` imported from a module searched its candidates again on
every call. The plan it settles on is now kept in a small fixed-size table,
per dispatcher and argument types, and a later call goes straight to it. The
table holds its entries weakly, so it never delays the release of an object.

`MUTSU_IMPORTED_MULTI_CACHE=off` turns the table off. A debug build derives
the plan again on every hit and asserts that it is the same.
