# Cheaper `my %h = <hash>` and `our $x` reads in modules

`my %bounds = self.get-bounds` ran the whole associative-store cascade even
though both sides were plain hashes. Such a declaration now copies the entries
into the new hash directly, as `my %h = <pairs>` already did.

Reading a module's `our $x` asks whether the module that owns the package is
merged into the running code. A package many modules share (`Math::...`) had
every one of them tested in turn on each read; the one that answered last is
now tested first.
