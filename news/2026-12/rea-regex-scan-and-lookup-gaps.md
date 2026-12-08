# Regex scanning, `~~ /re/.method` and `&::( $name )` gaps from the REA sweep

Four more parser gaps found by the REA-only ecosystem sweep (ADR-20342):

- A `{ ... }` code block inside a `{ ... }`-delimited `token` body was scanned
  as regex text, so the `<` of `(@c[0] +< 8)` opened an angle construct that
  swallowed the token's closing brace (WebSocket's frame grammar). The
  delimiter scanner now skips a code block as code whatever the delimiter.
- Character-class brackets do not nest: in `<-[,.#:[\ )>~+]>` the inner `[` is
  a member. Counting it unbalanced the enclosing `[ ... ]` group ("Unrecognized
  regex metacharacter ]"), which broke DOM::Tiny's CSS selectors such as `#id`.
- `$x ~~ / \w /.Bool` applies the method to the regex literal (JS::Minify).
- `&::( $name )`, `$::( "x" )` and friends allow whitespace inside the
  parentheses (ProcStats).
