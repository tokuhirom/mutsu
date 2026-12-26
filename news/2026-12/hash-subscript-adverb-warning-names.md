# Warnings about an undefined key name its variable

`%h{$k}:p`, `:k`, `:kv`, `:v` and the slice `%h{$k, "a"}` warn with "Use of
uninitialized value $k of type Any in string context", as the plain `%h{$k}`
did. `.Failure` on an exception records the frame that calls it.
