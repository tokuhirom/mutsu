# A class from a `need`ed file no longer sees the needing module's constants

`unit module N; need N::DateTime; our constant DateTime = N::DateTime;` made a
bare `DateTime` inside `class N::DateTime`'s methods read the module's
constant instead of the core type: the end of N's load handed its file-scope
names to every type registered during the load, including the ones the nested
`need` declared in their own file. Only the types N's own body declares get
them now, and a compound-named class (`class N::DateTime` at file scope) no
longer looks up `N`'s `our` symbols. NepaliDateTime builds core `DateTime`s
again (#22966).
