# Methods with a `*@args` parameter bind faster

A call to a method declaring a plain `*@args` always used the general
parameter binder. It now takes the same short path as other methods when the
arguments are scalars, objects or ordinary arrays. Sequences, lazy lists,
ranges, hashes and slurpies with a type, trait or `where` clause are bound as
before.
