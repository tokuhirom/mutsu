# Pass fallback compile seeds with the routine call

When a user routine takes the interpreter fallback, its fresh body compiler
needs the routine's sigilless and placeholder parameter names. The fallback now
passes those names directly to the compiler and its cache key. The two ambient
`Interpreter` fields that carried them are gone, so nested fallback calls keep
their own definition-site names. A nested attribute-trait regression pins the
sigilless capture across both calls (#11675).
