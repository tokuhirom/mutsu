# Types a module reaches through an already-loaded module are visible to its importer

`use XX::Exc; use UseM;` failed to compile `UseM` ("Function 'X::Zed::Err'
needs parens to avoid gobbling block") when `UseM` reached the class only
through `use CtxM`, and `CtxM` in turn through `use XX::Exc`: the types a
module's load makes visible were the ones the registry gained during that
load, so a dependency that an earlier `use` had already loaded contributed
nothing. A load now also records the types of the already-loaded modules it
re-`use`s, transitively, as their first load did. Red and Red::Driver::DuckDB
load with a cold cache again (#22498).
