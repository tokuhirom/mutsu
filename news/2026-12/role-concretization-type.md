# `.^concretization` answers a type of its own

`C.^concretization(R)` and `C.^mro(:concretizations)` returned the role `R`
itself. They now return the type that composing the role into the class makes:
it is named like the role, its metaclass is `Metamodel::ConcreteRoleHOW`, each
class has its own, and only that class and its objects match it.

A class without the role gets "No concretization found for R".
