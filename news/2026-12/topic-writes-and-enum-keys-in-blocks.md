# Writes of a block to `$_` and to a variable named like an enum key are kept

A block that declared something and also held a loop or a `given` lost its writes to the outer topic: `$_ = 0; { $_++; my class K { }; for 1 { } }; say $_` printed 0. The loop has a topic of its own, but the block's `$_` is still the outer one.

A closure that declared `my enum E <a cc x>` lost its writes to an outer `$cc`: the key `cc` was taken for a declaration of the variable. The two are different names, and both now work side by side.

`$_ = 9; { my @_ = 3 }` died with "Cannot modify an immutable Int (9)": a declared `@_` or `%_` without a value yet was read from the topic. It is a variable of its own now.
