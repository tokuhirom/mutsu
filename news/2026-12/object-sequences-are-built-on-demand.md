# A sequence of objects is built on demand

`$a ... $b` between two objects of one class computed all of its elements at
once, so it never returned when `.succ` did not lead to the endpoint. Only a
short head is computed now, and the rest when it is read (#24033).
