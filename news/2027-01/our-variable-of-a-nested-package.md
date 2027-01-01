# `our $n` in a package inside a module file is that package's variable

In a module file with `our $n` and a `module In { our $n; our sub s { $n } }`, the
subs of `In` read and wrote the `$n` of the file. They now use the one of their own
package. Methods already did.
