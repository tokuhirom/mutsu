# A skipped `while` at the end of a branch stays skipped

In `if $c { while $i < $n { ... } }`, a hot method or sub whose `$c` was false
ran the loop anyway once its body had been specialized. The jump past the
branch went to the end of the loop's last iteration instead of past the loop.
