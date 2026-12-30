# `.isa` and `.does` on objects of your own classes answer from memory

`$obj.isa(T)` and `$obj.does(T)` are methods of `Mu`, and a call went through
every built-in method table before reaching them, 6 to 14 microseconds each
time. The answer for a class and a type is now remembered until a type is
declared or changed. A class with its own `isa` or `does`, a user metaclass
and a subset are still asked each time.
