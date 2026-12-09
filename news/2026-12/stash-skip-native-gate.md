# A Stash's `.keys`/`.values`/`.AT-KEY` need no VM gate

Both method opcodes forced a `Stash` past the native method entry by name for
`AT-KEY`, `keys` and `values`. The stash answers them the same way on every
route, so the gates are gone (ADR-11276 §9.251). Behaviour is unchanged.
