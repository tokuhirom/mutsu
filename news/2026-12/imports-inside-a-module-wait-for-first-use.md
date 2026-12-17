# A warm load defers the imports a module makes

ADR-21203 amendment A2.1. When a precompiled module itself `use`s another
module, the routines that import brings in are now registered at their first
lookup, as a program's own top-level `use` already was. A method of the
importing class that calls such a routine by its bare name still finds it on
every call, and `Pkg::<&name>` sees it before any call.

A module that pulls in a large native binding through another module no longer
pays for every routine of that binding at load time.
