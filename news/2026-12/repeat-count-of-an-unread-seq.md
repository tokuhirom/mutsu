# `xx` and `x` count a `.map`, `.grep` or `gather` that has not been read

`7 xx @s.map({ ... })` gave an empty list and `"ab" x @s.grep(...)` an empty
string, because the count of a list that had not been read yet was 0. The list is
now read first, also in `[xx]` and `[x]`.
