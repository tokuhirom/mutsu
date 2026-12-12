# A user repository's own unit is what `use`/`require` imports

A `CompUnit::Repository` class on `$*REPO`'s chain can now answer `need` with a unit it
loads from its own storage, typically a `CompUnit::Repository::FileSystem` over a directory
that is not on the chain. Before, mutsu treated any answer as consent and looked for the
module on the built-in links again, so a module only the user repository held was reported
as not found (#21211).

A built-in repository's `need` now continues the chain consultation only when the
repository is itself a link of the chain. One a user link built is off the chain: its
`need` loads the unit for real, outside the consultation (so that unit's own `use`s ask the
chain as usual), and the request imports from the loaded unit. A `CompUnit` mutsu cannot
import from yet, such as a `CompUnit::Handle.from-unit` handle, is refused by name instead
of being reported as missing; #21291 tracks it.
