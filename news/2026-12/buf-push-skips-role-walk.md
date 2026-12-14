# `$buf.push` no longer walks the role parents on every call

A mutating method call on a named receiver (`$buf.push($byte)`) asked whether
the receiver was a `role R is Hash` pun by walking the role parents of its
class, cloning each parent list, on every call. A Buf or a plain class
instance now answers with two hash probes, and the walk itself borrows the
names instead of cloning them. Terminal::ANSIParser pushes one byte per
parsed character this way (#17429).
