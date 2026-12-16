# Compiled calls reach built-in class methods directly

A compiled method call on a built-in type object, such as
`Supply.on-demand`, `Supply.from-list`, `Supply.interval`, `Promise.in`,
`Thread.start` or `IO::Socket::Async.listen`, now runs that class method's
method-table row from the compiled resolver. It no longer goes through the
generic by-name method dispatcher. On a 1,586-file `t/` sample, these were
the busiest receivers left at the compiled resolver's generic tails
(#20195).
