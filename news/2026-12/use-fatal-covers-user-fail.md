# `use fatal` covers a `fail` or `die` of the program's own, and its whole scope

Under `use fatal`, a call of a `fail` sub the program declares goes to `die`
too, and to the program's own `die` when it has one. The pragma holds for the
whole file, routine, class or package it is written in, the last `use fatal` or
`no fatal` there wins, and `no fatal` ends the effect of one around it (#23957).
