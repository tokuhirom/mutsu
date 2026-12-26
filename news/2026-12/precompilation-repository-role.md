# `CompUnit::PrecompilationRepository` is a role

`CompUnit::PrecompilationRepository::Default` and `::None` do it, so a routine
that returns or takes a `CompUnit::PrecompilationRepository` accepts them, and a
class can do the role itself (#24341).
