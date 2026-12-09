# An attribute default reads its own module's constants

An attribute default such as `has Blob $!begin = K ~ self.boundary` reads
the constant `K` from the module that declares the class. Before this fix,
mutsu resolved `K` by name where `.new` ran. From the second construction on,
a caller with its own `constant K` got its own value instead, which in
HTTP::MultiPartParser was a Str instead of the module's Blob.

When the class registers, mutsu now captures the constants the default reads
by bare name, along with the lexical cells it already captured. They take
precedence over the caller's names while the default runs.
HTTP::MultiPartParser's suite now matches rakudo (#20613).
