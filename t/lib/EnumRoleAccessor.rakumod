# What Trait::Enum does: the methods a role adds take the role's own type
# parameter as a parameter type.
role EnumRoleAccessor[::Enum] {
    method compose(Mu $package) {
        my $attr = self;
        my $method = $attr.name.substr(7);
        $package.^add_multi_method($method, method () { Enum(self."enum-$method"()) });
        $package.^add_multi_method($method, method (Int:D $i) { self."enum-$method"() = $i });
        $package.^add_multi_method($method, method (Enum:D $enum) { self."enum-$method"() = +$enum });
        callsame;
    }
}
multi sub trait_mod:<is>(Attribute:D $attr, :$enum!) is export { $attr does EnumRoleAccessor[$enum] }
