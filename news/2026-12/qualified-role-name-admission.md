# A qualified role name in a type check skips the alias resolution

Every instance type check that the memo answers first asks whether the
type's name still means that type here. For a registered package-qualified
name (`ML::TriesWithFrequencies::Trieish`, checked on each `Trie` method
call) the alias resolution scanned the name three times and answered
nothing: such a name is no package alias, no module constant and no
parameterization. Only a bound `::T` capture under the whole name or its
first segment could rename it, so that is all the check asks now.
Trie-creation with 3,000 words costs 3.298G instead of 3.343G instructions
(-1.3%, callgrind, profiling build).
