# Closures that call methods, subscript or interpolate are called without a full frame

Calling a closure held in a variable (`my &f = -> $s { $s.chars }; f('abc')`) opened a full call frame when its body called a method, interpolated a string (`"<$x>"`) or ended with an element of a captured array or hash (`{ @a[$i] }`). Such bodies now take the light closure call. It opens no name scope when built-in methods on the arguments answer the calls, and a small one otherwise.
