### A custom trait on a role runs once

A `trait_mod:<is>` on a role declaration that the parse does not compose ran
twice: once for the hoisted forward registration, before the unit's lexicals
existed, and again when the declaration was reached. Only the in-place
registration runs it now (#22071).
