# Enum and class defaults, and `is copy` of a user type, bind on the light path

A default that is one bare word (`:$mode = slow`, `K $k = K`) is read from what
the word resolved to before, without running the default's code, and a method
checks it with its own type cache. A sub's parameter typed by a class, role or
enum now stays on the light call path when it is `is copy`, and when it is a
positional one with a default.
