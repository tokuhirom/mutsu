# `Lock::Async`'s recursion-aware methods are method-table rows

`Lock::Async.protect-or-queue-on-recursion` and
`.with-lock-hidden-from-recursion-check` were answered by a by-name intercept
in each of the VM's two call-method ops, so only a direct call compiled to one
of those ops reached them. They are now interpreter rows of `Lock::Async`
(ADR-21132 slice 5, D6 condition 2), reached from every entry:
`.^find_method(...)`, a quoted method name and `.^can` see them, and the two
intercepts are gone.

Part of #11276 and #21132.
