# Anonymous callables in a declaration list have distinct names

`my ($a, &) = 1, 2` now reports an assignment to `&ANON_VAR_1`.
The name belongs to the binding itself. After `my (&, &) = {1}, {2}`,
`ANON_VAR_1()` returns 1 and `ANON_VAR_2()` returns 2. A variable named
`&__ANON_CODE__` in the source keeps its own value (#24339).
