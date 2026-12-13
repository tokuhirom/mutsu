# A unit declaring its own precompilation subclass keeps the core classes

The `CompUnit::Precompilation*` classes come from a Raku prelude that is
skipped when the unit declares them itself. The skip test was any
`class CompUnit::Precompilation` in the source, so a unit declaring a new
subclass, like Pod::To::Cached's `class
CompUnit::PrecompilationRepository::Document is
CompUnit::PrecompilationRepository::Default`, lost the parent class and
failed to load (#21779). The prelude is now skipped only when the unit
declares one of the types the prelude itself provides.
