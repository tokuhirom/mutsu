# `my token NAME is export(:TAG)` in a grammar body is exported

US-ASCII's grammars declare their exported tokens lexically inside the grammar
body (`my token ALPHA is export(:UC :POSIX) { <.US-ASCIIx::alpha> }`). A
top-level or module-body token marked `is export` was exported, but in a
grammar (class) body the registration ran without the export step, so
`use US-ASCIIx :POSIX` died with "no such tag 'POSIX'". Both paths now share
`Interpreter::export_token_decl`, so a grammar body's token is exported under
its tags (#21393).
