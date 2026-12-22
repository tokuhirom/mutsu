# A call passing a plain array compares its type, not a rebuilt key

A method call site that remembers how to run its method compares the new
arguments with the ones it was decided for. An untyped `Array` or `List`
argument was compared through a freshly built key list; it is now compared by
its type alone, as a number or an object is.
