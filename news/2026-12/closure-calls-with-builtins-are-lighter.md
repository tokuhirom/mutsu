# Closures that call a built-in function or a method on `$_` are called without a full frame

Calling a closure held in a variable took a full call frame when its body called a built-in function (`-> $n { sqrt($n) }`) or a method on the block's implicit topic (`{ .name }`). Such bodies now take the light closure call too, unless the method may write the variable the topic is.
