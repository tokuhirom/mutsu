# Module resolution walks `$*REPO`'s chain

mutsu used to keep two search structures side by side: a list of path specs
(`ModuleState::lib_paths`) that `use`, `need` and `require` searched, and a
`$*REPO` chain of `CompUnit::Repository` objects built alongside it so the
repository API could answer. A program that changed `$*REPO` itself was only
half seen: a link it bound was read off the chain by a separate helper, and a
repository it took off the chain was still searched, because its path stayed
in the list.

Following ADR-20604 (option A), the chain is now the only search structure.
`use lib`, `-I`, `MUTSULIB`, `RAKULIB`, the site repository and
`CompUnit::RepositoryRegistry.use-repository` put links on it, and
`resolve_module_path` walks it from the head, searching FileSystem and
Installation links natively and the bundled batteries as the implicit tail.
The path list the parser's module scan and the script runner read is derived
from the chain on demand. Rebinding `PROCESS::<$REPO>` back to an earlier head
now drops the repositories added since, as it does on rakudo.

This is the first step towards user-defined repositories on the chain
(`CompUnit::Repository::Mask`, #20604).
