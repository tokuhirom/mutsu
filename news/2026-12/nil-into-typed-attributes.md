# `$!x = Nil` no longer leaves a compiled method

A method that resets an attribute with `$!x = Nil`, or stores a type object
(`$!x = Int`) into one declared `Int`, `Str`, `Num` or `Bool`, stopped running
compiled at that statement on every call. The reset value (the `is default` or
the declared type object) is now stored directly.

A method that writes several untyped or `Int` attributes also lost about 9% to
a type check it did not need; that check is gone.
