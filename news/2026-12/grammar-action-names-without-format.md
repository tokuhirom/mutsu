# Grammar action calls build candidate method names more cheaply

Calling the action for a proto candidate (`token thing:sym<a>`) looks the
method up under each spelling the declaration could have used. Those names
were built with `format!`, about 1,200 instructions each; they are now joined
directly into an exact-size string. The proto-candidate wrap check also skips
building its names when no method is wrapped anywhere. On the Armenian
benchmark's grammar the action-name lookup dropped from 40M to 13M
instructions.
