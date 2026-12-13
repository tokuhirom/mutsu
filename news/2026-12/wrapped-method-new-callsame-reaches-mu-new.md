# A wrapped `method new` still defers to `Mu.new`

A wrapped method's dispatch frame listed only its user MRO tail, never the
native base candidate an unwrapped call defers to last. A wrapped
`method new(*%args) { my $self = callsame; ... }` therefore got `Nil` back from
its `callsame`. OO::Monitors wraps every method of a `monitor`, so Curlie's
`Curlie.new` died with "No such method 'opts' for invocant of type 'Any'". The
wrapped frame now ends with the same candidates as the unwrapped one,
`Mu.new` and the default `gist`/`Str` rendering included.
