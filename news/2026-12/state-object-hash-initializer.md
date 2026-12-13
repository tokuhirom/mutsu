# `state %h{K} = ...` is an object hash

A `state` hash declared with a key type (`state %h{Any:U} = ...`) dropped
the key type when its initializer was stored, so the initializer was keyed by
stringified keys and every later lookup by a type object missed ("Use of
uninitialized value of type Str in string context"). It keeps the key type the
declaration gave it now, as `my %h{K} = ...` does. Getopt::Long's converter
table is such a hash.
