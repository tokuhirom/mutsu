# A role puns through its HOW's user `make_pun`

A role whose HOW has a user `make_pun` mixed in (`R.HOW does role { method
make_pun($obj) { ... } }`) now puns to the type that hook returns. Rakudo's
`R.new` asks the role HOW's `pun`, which caches what `make_pun` built, and
mutsu now does the same: the hook runs once per role, and `R.new`, `R.^pun`
and `R.m` all use the type it returned.

Before, mutsu always composed its native pun, so a hook that added stub methods
to the pun (Punnable's way of punning a role with required methods) never ran,
and `R.new` died with "Method 'r' must be implemented by R2". Punnable's
`t/01-punnable.t` now passes, as it does on rakudo (#21186).

The HOW-hook call is shared with the existing `specialize` hook
(`call_role_how_hook`).
