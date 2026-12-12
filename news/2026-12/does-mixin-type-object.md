# `.does` with a mixin type object

`("foo" but Type).does(Str but Type)` answered False: since `.does` stopped
looking roles up by name (#20631), an argument that is a mixin type object fell
through to the "a value stands for its type" branch. `.does` now takes such a
type object apart the way smartmatch does — the receiver must do its base type
and every role mixed in — through one helper both share
(`Interpreter::mixin_type_object_parts`). Needle::Compile's `StrType` checks pass
again (#21438).
