# A CStruct object is a CStruct inside its own BUILD

A Raku-allocated `is repr('CStruct')` object owns a native body (ADR-11209).
mutsu used to allocate it only after construction finished, so inside
`BUILD` and `TWEAK`:

- `self.REPR` was `P6opaque`;
- a native call taking `self` was refused ("expected argument 1 with CStruct
  representation, but got a P6opaque");
- `nativecast(Pointer, self)` was NULL.

Math::SparseMatrix::Native's `BUILD`, which calls
`create_sparse_matrix(self, ...)`, died in every test file (#20178).

The body is now allocated as soon as the object exists, before `BUILD`, as
rakudo's `CREATE` does. Every constructor path does this: `.new`, `bless`, and
a class with its own `new`. An attribute initializer `BUILD` left alone then
lands in the body too. As on rakudo, it does not overwrite a native field that
a call in `BUILD` already filled.

A method reading `$!field` on a CStruct also re-reads the field from C on
every call. Before, the cached fast method call skipped that re-read, so a
call made after C changed the struct saw the value from the first call.

Math::SparseMatrix::Native now passes all its test files except two:
`07-values-operations` fails the same way on rakudo, and
`02-access` test 10 is #20185.
