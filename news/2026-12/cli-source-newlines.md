The CLI now reads CRLF script files and standard input as LF source, as
Rakudo does. Inline source passed with `-e` keeps its original characters.
This fixes the final failing test in Template::Nest.
