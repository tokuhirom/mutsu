An enum takes `is export(tag => 1)` as an export trait with a tag.
A space before the parentheses still starts the enum values. An unknown
routine in an export trait now reports both the failed compile-time lookup
and the undeclared routine (#25039).
