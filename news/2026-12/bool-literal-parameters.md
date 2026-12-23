# `multi f(True)` and `multi f(False)` are no longer ambiguous

A `True` or `False` in a signature was read as a plain `Bool` parameter, so two
such candidates were an ambiguous call, and a lone `sub f(False)` took `False`.
As in rakudo, the argument is now smartmatched against the value: `True` takes
every `Bool`, `False` takes none, and either is narrower than `Bool $` (#23112).
