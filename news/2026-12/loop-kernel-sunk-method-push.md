# `@a.push($v);` as a statement runs in a loop kernel again

Since #22297 a sunk method call statement pops its value with `SinkPopKeepProxy` (a Proxy
the call hands back is not FETCHed). Loop kernels admitted only the plain `SinkPop`, so a
loop whose body was `@a.push($i * 3 % 1000);` (with the semicolon) stopped compiling to a
kernel and ran every iteration through the bytecode loop. A kernel value is never a
Proxy, so kernels now pop it like `SinkPop`.

The push loop of Raku++'s `arraypush` benchmark (200,000 pushes) runs in a kernel again.
