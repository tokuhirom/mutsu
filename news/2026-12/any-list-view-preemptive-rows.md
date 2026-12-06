# Any list views resolve through method rows

The built-in method resolver now uses `Any` handler rows for list-derived
methods that depend on an object's own `list`, and for `flat` when an element
implements `Iterable`. These rows run before pure defaults and decline when
the ordinary method row already has the answer. The two dedicated native
dispatch checks for these cases are gone.
