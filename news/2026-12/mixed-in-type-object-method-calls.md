# Faster method calls on a type object with a role mixed in

A method call on `P but R`, where `P` is a type object, looked through the
mixed-in roles and found its method again on every call. The method is now
found once per call site and kept until a class, a role or a method changes.
