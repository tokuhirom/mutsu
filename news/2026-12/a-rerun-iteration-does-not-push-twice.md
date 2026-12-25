# A loop no longer pushes or counts twice when it leaves native code

A hot loop runs as native code until something it cannot handle turns up, such
as an integer that outgrows 64 bits. The iteration is then run again from its
start. `@a.push($x)` and `%h{$k}++` had already happened by then and happened a
second time, so `for ^100 -> $i { @a.push($i); $p = $p * 3 if $i > 50 }` left
101 elements in `@a`. What the abandoned iteration pushed and counted is now
taken back first (#23932).
