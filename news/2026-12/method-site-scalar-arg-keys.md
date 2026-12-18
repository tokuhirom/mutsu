# A cached method call compares `Int`, `Num`, `Str` and `Bool` arguments by type directly

A method call site that has a cached plan checks, on every call, that the arguments have the
same types as when the plan was made. A class instance argument was already compared by its
class directly; an `Int`, `Num`, `Str` or `Bool` argument went through the full argument-key
builder instead. Those four now compare by their type too, which saves about 400 instructions
per call with one such argument (#18267).
