# Blocks handed to `.max`, `.min`, `.unique`, `.classify` and the like cost less

A built-in that calls a block once per element (`@pairs.max({ .value })`,
`@a.classify({ ... })`, `.unique(as => ...)`) no longer builds a full call
frame for each call.
