# Fixture for t/modules/outer-package-compound-class-import.t (#21572).
unit module OuterPackageCompound;

# The head `X` names CORE's exception package, so rakudo installs the stub
# `X::OuterPackageCompound` inside it and the importer reaches the class as
# `X::OuterPackageCompound::Boom`.
class X::OuterPackageCompound::Boom is Exception {
    method message() { 'boom' }
}

sub boom() is export { X::OuterPackageCompound::Boom.new.throw }
