# An EVAL's parse no longer copies the caller's type names into the CORE type fold

The parse-time fold of CORE type names in `nqp::` operands must not fold a name the unit
binds, and an `EVAL` binds every type name its caller sees. Each `EVAL` checked every
foldable CORE name against the caller's type set and copied the matches. The fold now keeps
the caller's set by reference and asks it only about the names it actually meets.

Part of the EVAL fixed-cost work of #22586 (ADR-22586 D5).
