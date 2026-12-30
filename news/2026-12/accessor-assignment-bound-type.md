# An assignment through an accessor respects the variable the attribute is bound to

After `$!x := $v` with `my Int $v`, `$o.x = 'no'` stored the string in `$v`,
and `$o.x = Nil` ignored the variable's type and `is default`. The assignment
now goes by the container it writes, as `$!x = 'no'` inside the class did.
