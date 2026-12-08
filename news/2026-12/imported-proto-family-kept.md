# A module keeps the proto family its own `use` imported

Two modules can export a proto of the same name. A module that imported one
of them now keeps that family when the program later `use`s the other. Before,
calling the module's `&name` dispatcher resolved the proto by name. The name
then reached the program's later import, and the call went to the other
module's family. LLM::RetrievalAugmentedGeneration's `VectorDatabase`
defaults its distance function to `&euclidean-distance` from
`Math::DistanceFunctions`. Its test also imports
`Math::DistanceFunctions::Native`, and mutsu called the native routine
instead (#20433).

A family that a module's `use` bound lexically is its captured candidates
alone (#19950). Calling its dispatcher no longer takes the by-name proto
path, which resolves the proto from the caller's scope. A nontrivial proto
still runs first, because it travels with the dispatcher. A family that only
grew since its capture (#15925) keeps the by-name path.
