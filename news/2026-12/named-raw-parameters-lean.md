# Passing a parameter on to a method's `:$x is raw` or `*%rest` is faster

A method call that hands a read-only parameter of the calling routine to a
named `is raw` parameter or to a named slurpy no longer goes through the
general argument binder, and a method with a named `is raw` parameter runs on
the same light call frame as one with a plain named parameter.
