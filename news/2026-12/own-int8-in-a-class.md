# A `my subset int8` is the program's own type inside a class too

A `my subset` with the name of a native type was taken for the native one by
the methods of a class: a `multi method` candidate typed by it was never
chosen, and a variable or an `is copy` parameter wrapped its value. They use the
subset now, and code outside its scope still means the native type (#24875).
