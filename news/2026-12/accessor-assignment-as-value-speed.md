# `$o.x = 5` as the last statement of a block is no longer slow for good

The value of such a block is the attribute's container. Handing it out moved
the attribute into a cell, and from then on every assignment to that attribute
of that object took the general path, whoever made it. Assignments now write
the cell directly, and a block that ends in one gets the light call other
blocks have.
