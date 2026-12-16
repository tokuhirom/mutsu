# A `:=` rebind of a `state` scalar lasts for that call only

`state $m = 0; ...; $m := $v` (directly or from a closure) no longer carries
the rebind into the next call of the routine. The next call has the original
state container again, as in Rakudo (#22371).
