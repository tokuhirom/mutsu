# Objects of your own classes in built-in operations

What a built-in operation reads of an object of a user class now follows Rakudo more closely (#26055).

- `+C.new` and `sqrt C.new` of a class that is `Cool` but has no `Numeric` throw instead of answering a number; `sqrt`, `floor`, `sin` and the other numeric routines ask such an object for its `Numeric`.
- `Date(...)` and `DateTime(...)` of a `Cool` object throw `X::Coerce::Impossible`, and an object of a subclass of `Str` or `Int` is read as its text or number. `IO::Path(...)` takes the text of a `Cool` object and refuses any other.
- `eager` of a hash, a set or a capture is a list of what it holds, `eager` of an object is its own `eager` or `list`, or a list of the object.
- The set operators read a `Cool` object through its own `list`, and any object through its own `Set`.
- `say \(K.new, 1)` shows the `.raku` of the object, `\(K.new, 1)`, and the message of a failed `.invert` names the class.
