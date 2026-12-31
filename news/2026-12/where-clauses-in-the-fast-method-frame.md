# `where` clauses that run code no longer slow a method's call down as much

A method that is the only one of its name and whose parameter has a `where` clause that runs code
(`method m($s where .chars > 2)`, `where { .defined && $_ %% 2 }`) used to be bound by the full binder on every call.
Its clauses now run in the frame the body gets, in parameter order and after the defaults they can read. A clause that
reads a later parameter, declares something or needs the caller's frame keeps the full binder. So does a call whose later
arguments do not have their parameters' types, so that the clause still comes before their refusal.
