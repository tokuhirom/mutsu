# Closures that store into an outer array or hash are called without a full frame

A closure held in a variable whose body stores into a captured container (`-> $i { @a[$i] = 1 }`, `-> $k { %h{$k}++ }`, `-> $v { @a.push($v) }`) now takes the light closure call. Two slowdowns are fixed as well: a `start` block that is a single call kept its thread while it waited in an `await`, and `for ^$n` with a `$n` from the command line left the integer loop.
