`Mu.bless` now rejects positional arguments with the usual arity error,
including arguments forwarded from a custom `new` method. Named attribute
initializers continue to work.
Subclasses of native types still delegate `new` to their positional native
constructor, whether called on a type object or an instance.
