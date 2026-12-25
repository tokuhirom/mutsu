# `.new` with named arguments skips `new` candidates that need a positional one

When every `new` of a class requires a positional argument, a call with only
named arguments can reach none of them, so the default constructor runs. That
answer now depends on the class alone (#23856). Before, each such `.new` built
the type key of all its arguments and looked the answer up under it. The nodes
of `ML::TriesWithFrequencies` and the types of `Data::TypeSystem` are built this
way.
