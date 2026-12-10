# `OUR::{"name"}`, `EXPORT::ALL::` inside a module, and `my` exports in the stash

Three package-stash gaps that Termbox's `t/imports.t` hit together (#20846):

- An unsigiled key stored through `OUR::` (`OUR::{"a"} = 1`, `OUR::<b> = 2`)
  was stored as the scalar `$a`, so `OUR::<a>` read `(Any)`. It is now
  stored as a member of the current package's stash, the way `Pkg::{"a"} = 1`
  stores it.
- `EXPORT::ALL::` written inside a module named a package literally called
  `EXPORT::ALL`, which listed only the exported subs. It is now the module's
  own export stash (`M::EXPORT::ALL::`), so a `my constant … is export` shows
  up too. The Termbox idiom of re-publishing every export under a shorter
  name (`for EXPORT::ALL::.kv -> $k, $v { OUR::{…} = $v }`) works.
- A `my constant … is export` was listed in the package stash (`M::.keys`).
  An `our` export still is. It comes from the `our` store, not from the
  export table.

Termbox's `t/imports.t` "Plain use exposes correct symbols in Termbox" now
matches raku. A remaining root-package listing duplicate (`GLOBAL::{"a"}` also
lists `$a`) is #20913.
