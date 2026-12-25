# A `my method` is found by scope

The `my method` and `our method` of a class can be called as routines in the
class body's scope (`hidden(self)`, `&hidden`, `self.&hidden`). mutsu looked the
name up along the callers. So a class in a sub lost its `my method` when the sub
ran again, two classes with a `my method` of one name both got the last one, and
a role's `my method` or the short name of an `our method` was not found at all.

They are now compiled as the lexical routines they are. A named invocant
(`my method h($s: )`) no longer hides `self` (#23681).
