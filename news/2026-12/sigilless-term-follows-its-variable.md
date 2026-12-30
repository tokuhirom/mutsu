# A sigilless term follows the variable it was bound to on every call

`my \z = $w; $w = 8; z` in a sub answered the old value of `$w` from the second
call on, and handing `z` to an `is rw` parameter died. The term is another name
of the variable again, however often the sub is called.
