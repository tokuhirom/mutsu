# The bundled Rakudo core modules come from Rakudo 2026.12

`NativeCall::Types`, `NativeCall::Compiler::GNU` and `Telemetry` are the files
of the 2026.12 release now (#23478). The other bundled core modules did not
change between the two releases.

2026.12 also renamed two classes of the compiler: `nqp::getcomp("Raku")` answers
a `Raku::Compiler` and `nqp::gethllsym("default", "SysConfig")` a
`Raku::SysConfig`, where both names began with `Perl6::` before. mutsu follows,
since `Telemetry` loads the first one by name.
