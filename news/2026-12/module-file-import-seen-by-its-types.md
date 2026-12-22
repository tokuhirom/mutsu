# A module's own imports reach the types it declares

A module file with no `unit` declaration (`use A::Git; role A::CI ...; class
A::NativeCI { has $!git = Git.new }` in `A/CI.rakumod`) lost its imported short
type names in the attribute defaults of its classes when one of its types had
the module's own name: `Git` read as undeclared. The names a file imports now
belong to every type the file declares. They also stay visible when some other
class has a nested type of the same short name. App::Racoco's Coveralls
reporter hit this (#23078).
