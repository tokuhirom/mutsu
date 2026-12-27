# The signature constraint of a `&c:(Int --> Str)` parameter is kept whole

`.signature_constraint` of such a parameter answers its `Signature` instead of
the type object. A refused argument is told both return types:
"expected :(Int $ --> Str) but got :(Str $x --> Int)". `.expected` and `.got` of
the exception are `Signature` objects.

As in Rakudo, the signature behind a named parameter (`:&c:(Int)`) constrains
nothing: any callable is taken (#24932).
