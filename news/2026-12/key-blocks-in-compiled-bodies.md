# `.first`, `.sort`, `.max` and `.min` with a block stay in compiled bodies

A hot method or sub left its compiled body at `@a.first({ $_ > 1 })`,
`@a.sort({ -$_ })`, `@a.max({ ... })` and `so @a.grep({ ... })`. When the block
only computes with its element, constants and the method's own variables, it now
runs once per element inside the body, with no closure made. Where the element a
`.first`, `.max` or `.min` finds could be written to, the interpreter still
answers, with the element's container.
