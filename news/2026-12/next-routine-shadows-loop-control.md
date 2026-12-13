# A routine named `next`, `last` or `redo` is called as a listop

`sub next($a, &b) { ... }; next 1, { 3 }` died with "Two terms in a row". The statement form and the bare term already let a routine of a loop-control name in scope take the name over, but the listop-call path refused every keyword as a call head. It now treats `next`, `last` and `redo` as ordinary routine names when such a routine is in scope. Date::Calendars' calendar algorithms call their own `next` that way (#21669).
