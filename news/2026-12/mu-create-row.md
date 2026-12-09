# `Mu.CREATE` is a method-table row; `callsame` from a user `CREATE` works

`.CREATE` is answered by a row of `Mu` instead of a by-name check in the
method dispatcher, and the same body is the base candidate of a user `method
CREATE`, so `callsame`/`nextsame` inside one now allocates the instance (it
answered `Any` before). The dispatcher's late constructor walk and the
deferral to `Mu`'s base rows ask the method table for the names instead of
listing them (ADR-11276 §9.223).
