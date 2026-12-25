unit module AddsPrivateMethodTrait;

# Traits that give the class of an attribute or a method a private method.
multi trait_mod:<is>(Attribute:D $attr, :$with-checker!) is export {
    my $name = $attr.name.substr(2);
    $attr.package.^add_private_method("has-$name", method { "has $name" });
}
multi trait_mod:<is>(Method:D $method, :$with-twin!) is export {
    my $name = $method.name;
    $method.package.^add_private_method("twin-$name", method { "twin of $name" });
}
