# A parametric role family composes at parse time

A role declared as several parametric candidates (`role R[$x] { ... }` and
`role R[$x, $y] { ... }`) whose bodies run statements now composes with each
class that does it when the class closes, as rakudo does. Each class takes the
candidate its arguments select, and when the unit later adopts the roles, each
class's methods keep the bodies of that candidate instead of the last
registered one. A `BEGIN` after such classes now runs at parse time instead of
waiting in the prologue (#20911 slice 3).
