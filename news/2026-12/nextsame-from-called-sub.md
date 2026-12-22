# `nextsame` in a called sub leaves that sub

When a multi candidate called a plain sub that said `nextsame` or `nextwith`,
the second and later calls returned the next candidate's value from the multi
call itself, so the rest of the candidate never ran (#23050). A routine on the
typed register tier (TRIR) had no boundary for a `return` signal raised by a
call inside it. It now takes the signal as its own value, by the same test as
the untyped call path.
