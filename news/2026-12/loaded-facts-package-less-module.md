# A parse-time `use` reads a package-less module's exports from the module

The facts a parse-time `use` reads from the module it loaded now include the
exports of a module file without `unit module`, which were filed only under
`GLOBAL`. Until now the static scan of the module's source supplied them.
`MUTSU_TRACE=scan` names every routine the scan supplies that the loaded
module does not: the measurement ADR-17558's plan uses before a compiling parse
stops scanning module sources (#17558).
