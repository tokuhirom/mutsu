# `move` and `chdir` treat links as Rakudo does

`move` copies and deletes: it writes through a link to a file and refuses a
directory, also behind a link, where it used to replace the link. `$*CWD` keeps
the links of the path given to `chdir`, so `chdir ".."` goes back to where the
link is. `IO::Path.chdir` is new.

A move of a file to itself, by another spelling of its path or through a linked
directory, keeps the file; Rakudo deletes it.
