# Fixture for t/grammar/grammar-body-my-token-export.t (#21393): lexical
# tokens exported from a grammar body, as US-ASCII's US-ASCIIx does.
grammar GrammarBodyTokenExport {
    token alpha { <[a..z]> }
    my token ALPHA is export(:UC :POSIX) { <.GrammarBodyTokenExport::alpha> }
    my token DIG is export(:UC) { \d }
}
