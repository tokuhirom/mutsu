# A method's Proxy is FETCHed at its return, not when the call is sunk

A plain method that returns a `Proxy` now decontainerizes it on return, on
every dispatch path (type-object and `.VAR` receivers and private methods
included), as rakudo does. A sunk method call no longer FETCHes the Proxy an
`is rw` / `is raw` method hands back. Before, a sunk call FETCHed it, and a
plain method's return skipped the FETCH on several paths, so FETCH ran too
often in one place and not at all in another (#22297).
