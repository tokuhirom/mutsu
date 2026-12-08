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

A dispatcher's captured family now takes the by-name proto path only when the
proto the name reaches was declared in the package of one of its candidates
(`live_proto_declared_with`). A family that merely grew since the capture
(#15925) keeps that path.
