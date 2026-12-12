# A parse-time `use` reads a module's exported variables from the module

The facts a parse-time `use` reads from the module it loaded now include the
variables and constants the `use` imports. These are what the module's export
table lists under the `use`'s tags, plus what its `sub EXPORT` returned for
that `use`, names the hook computed included. An exported enum or class in the
export table now counts as one of the module's types, not as a variable.
`MUTSU_TRACE=scan` compares them with the static scan of the module's source in
both directions. Over the `t/` files that `use` a non-core module, the
variables only the scan supplies dropped to 19, each a type-or-term
classification difference or a scan over-approximation (#17558).
