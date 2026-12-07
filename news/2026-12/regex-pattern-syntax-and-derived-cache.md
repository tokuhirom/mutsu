# Separate regex pattern syntax from matcher caches

Regex patterns now keep their parsed syntax in a distinct value from the
matcher analyses derived from it. Mark-exact regex levels are part of that
syntax, while each changed pattern gets fresh compiled matcher state. This
prepares the structural regex parser to move below the main parser without
carrying runtime cache types into the lower layer.
