# A precompiled module's BEGIN values share its mainline containers too

#20021 asked whether ADR-19885's container sharing survives precompilation:
`my $r := BEGIN { $x }` and `BEGIN { [\($u)] }` in a module that is loaded
from the precompilation cache. It does, and no adoption record needs
serializing.

The cached bytecode still runs the module's BEGIN prologue in the module's
own frame when the module loads. BEGIN replay (ADR-18012) records only bodies
whose results it can encode faithfully, and it never records a value that
holds a container.

`t/modules/compunit/precompiled-begin-shares-mainline-container.t` loads a
fixture module twice, once cold and once from its own cache directory, and
checks each load against rakudo's `9,5,7`.
