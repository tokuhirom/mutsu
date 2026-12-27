# Perl constructs are refused with their place and what to write instead

`/a/i`, `s/a/b/g`, `"@{[ ... ]}"`, `"${name}"`, `"$#a"`, `"$& ..."`, `$x ?? 1 : 2`
and a heredoc without its terminator now get the error Rakudo gives, with the
place in the source. In a string, `"${name}"` is answered with `{$name}`. The
same constructs inside a regex and in the replacement of a substitution are
refused too (#25211).
