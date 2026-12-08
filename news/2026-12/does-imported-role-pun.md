# `does` an imported role is not an `is` pun

`use P3; class K does CP { }`, where `P3` exports `role CP { has @.contexts }`:
from then on `CP.new(contexts => (1, 2)).contexts` was `$(1, 2)` instead of
`[1, 2]`. Class composition told a `does` role from an `is` pun by comparing
names. The parent list carried the imported role's resolved name `P3::CP`,
while the `does` list kept the spelling `CP`. So the composition was taken for
an `is CP` pun, and an attribute-less class was left under the role's own
name, which the role's real pun then reused. The two lists are now matched by
what each name resolves to (#20512). A genuine `is CP` pun leaves that
class under the role's name too, so it now carries the role's attributes:
`role CP { has @.c }; class S is CP { }; CP.new(c => (1, 2)).c` is `[1, 2]`.

Getopt::Advance builds its messages as `ContextProcessor.new(contexts => [...])`
while it declares `class SaveContextProcessor is ContextProcessor`. Its
`for @!contexts -> $context` then saw one Array, and every option failed with
"No such method 'success' for invocant of type 'Array'".
