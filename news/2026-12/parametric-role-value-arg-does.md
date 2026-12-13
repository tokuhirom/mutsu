# A curried role with a string argument matches its instances

An instance of a class that composes a parametric role with a string value
argument (`class C does R['team']`) now smartmatches and `.does` that curried
role: `C.new ~~ R['team']` and `C.new.does(R['team'])` are True, as in rakudo.
The class kept the argument's source spelling `'team'`, which the check read as
a type named `'team'` rather than the string. WebService::FootballData's
`t/14-table-row.t` passes.
