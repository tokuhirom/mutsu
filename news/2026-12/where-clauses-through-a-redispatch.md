# `where` clauses of methods reached through `callsame` and qualified calls

A method whose `where` clause compares with an integer (`method m($x where * > 0)`)
asks that clause on every call again when it is reached through `callsame`,
`callwith`, `nextsame`, `nextwith`, a wrapper or a qualified name
(`self.A::m($x)`). After a few calls that passed the clause, a later argument it
refuses was accepted. Only development builds after 2.1.0 were affected.
