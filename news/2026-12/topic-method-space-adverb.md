# `.method :adverb` passes the adverb to a topic method call

A topic method call followed by whitespace and a colonpair (`.fill :preserve`)
was parsed as the colon argument list `.fill: preserve`, so the method got the
bareword string `"preserve"` as a positional argument. It now passes
`:preserve` as a named argument, as `$_.fill :preserve` already did and as
rakudo does. Found with Cairo's README example.
