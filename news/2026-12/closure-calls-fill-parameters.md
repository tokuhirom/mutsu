# Blocks with optional or named parameters are called without a full frame

Calling a block held in a variable took a full call frame when its signature had an optional or a named parameter (`-> $a, $b = 2 { ... }`, `-> $a, :$b { ... }`). When each default is a plain literal, such a call now lays the arguments out first and takes the light closure call. A store into an element of an outer array or hash (`-> $i { @a[$i] = 1 }`, `-> $k { %h{$k}++ }`) is shorter as well.
