# A required module's signatures name its own types

Getopt::Advance::Helper imports its own `class Style`, then runs
`require Terminal::Table <&array-to-table>` inside a routine. Terminal::Table's
`Generator.new(Style :$style! is copy)` was registered while that routine's
env was live, and the registration-time rewrite of type aliases
(`canonical_signature_param_types`, #11555) read the requiring code's import:
the constraint became `Getopt::Advance::Utils::Style` and rejected
Terminal::Table's own `Style`. The rewrite now skips an env binding that only
another unit imported, so the constraint keeps the module's own meaning
(#20534).
