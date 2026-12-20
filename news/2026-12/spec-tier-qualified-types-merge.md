# Specialized method bodies cover qualified class types and long methods

The specializing tier (ADR-22739) now compiles method bodies that declare
`my My::Pkg::Node $x`, read `%h{$k}:p` in a scope with `use` statements, or
are longer than 256 operations. The `merge` method of
ML::TriesWithFrequencies hit all three and ran on the frame; it now runs as a
specialized body.
