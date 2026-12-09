# `Match.make` answers through its row at every call site

A `.make` call on a Match held in a variable used to be answered by a
dedicated intercept in the VM's mutating method-call path, a second copy of
what the `Match.make` method row already does. The intercept is gone; both
call forms now share the row (ADR-11276 §9.258).
