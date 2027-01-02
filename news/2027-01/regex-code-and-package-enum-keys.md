# The code of a regex reads the enum key of its own package

With `enum E (KV => 87)` in a package, `KV` in the code of a regex in that
package (`/a { make KV }/`) was the constant `KV` of the program or of a module
it imported, if there was one. It is the key of the package's enum again.

A parameter or a `my \KV` of the routine or block around the regex is nearer
than that key, and the code now reads it.
