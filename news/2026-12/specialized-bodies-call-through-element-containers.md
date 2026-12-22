# Specialized method bodies call through element containers and build Hashes

A specialized method body that called a method on a list element
(`@!stack.tail.get-transform-bounds`) stopped there on every call: `.tail`
answers the element's Scalar, and the body only called methods on bare
objects. It now looks through the container, as the plain frame does. The
same bodies also build `%(k => v, ...)` literals themselves and remember
that a Hash passes a `--> Map:D` return check (and a List or Array a
`--> List` one), instead of handing the rest of the method to a plain frame.
Math::NIntegrate's variable transformers were the motivating case.
