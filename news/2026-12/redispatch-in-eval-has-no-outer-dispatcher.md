# `callsame` in an `EVAL` no longer reaches the routine around it

`callsame`, `nextsame`, `callwith`, `nextwith`, `nextcallee` and `lastcall` in
`EVAL`ed code acted on the dispatcher of the multi candidate, method or
wrapper that ran the `EVAL` (#23054). As in Rakudo, they now die with "is not
in the dynamic scope of a dispatcher". `samewith` still re-calls the enclosing
routine, and a dispatcher the `EVAL`ed code starts itself works as before.
