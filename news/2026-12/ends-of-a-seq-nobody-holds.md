# `@l.sort.head` reads the sorted `Seq` directly

`.head`, `.first`, `.tail` and `.elems` of a `Seq` that already has its elements
and that only the call holds used to take the elements out, build a List and
dispatch the method on it. They now read the one element, or the number.
