# Hot methods read `@!a[$i]` without copying the array's handle

A compiled method body fetched the attribute's array and then indexed it, with
a reference count up and down per read. It now reads the element where the
array is. The machine code of such a body also asks for an attribute, `self`
or a variable holding an object directly instead of going through the generic
executor for each.
