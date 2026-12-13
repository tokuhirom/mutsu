# Faster built-in methods on strings and numbers inside small subs

A sub such as `sub f($s) { $s.chars }` calls a built-in method on a plain
string, number or Bool. Its call site now remembers which built-in answers
that method, so later calls go straight to it. The call no longer looks the
method up by name every time. Such a call costs about a third fewer
instructions. A user `augment` of the type still wins.
