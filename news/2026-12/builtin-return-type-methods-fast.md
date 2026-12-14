# Methods with a builtin return type are called faster

A method that declares a builtin return type, such as `method name(--> Str)`,
always took the general, slower way to set up its call, because its return
check was thought to need the method's full scope. Checking a builtin type
like `Str`, `Int` or `Cool` needs none of it, so these methods now take the
same light frame as one with no return type. The return value is still
checked on every call. A small method of this kind costs about a sixth less
to call.
