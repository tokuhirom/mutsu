use Test;

# A trait handler may add an attribute to the class whose body is being
# compiled (`^add_attribute`); the class keeps it (#24215).
plan 8;

multi sub trait_mod:<is>(Method:D $method, :$counted!) {
    my $class := $method.package;
    unless $class.^attributes.first(*.name eq '$!count') {
        my $attribute := Attribute.new(:name<$!count>, :type(Int), :package($class));
        $class.^add_attribute($attribute);
        $class.^add_method('count', my method count {
            $attribute.get_value(self) // $attribute.set_value(self, 5)
        });
    }
}

class Plain {
    has $.first = 1;
    method a is counted { }
    method b is counted { }
}
is Plain.^attributes.map(*.name).join(' '), '$!first $!count', 'the class lists the attribute once';
my $plain = Plain.new;
is $plain.count, 5, 'the attribute can be set on an instance';
is $plain.count, 5, 'and read back';
is $plain.first, 1, 'the declared attribute keeps its value';

sub nested {
    my class Inner {
        has $.first;
        method a is counted { }
    }
    Inner.^attributes.map(*.name).join(' ') ~ ' ' ~ Inner.new(first => 3).first
}
is nested(), '$!first $!count 3', 'a class declared in a routine keeps it';
is nested(), '$!first $!count 3', 'on the second call too';

multi sub trait_mod:<is>(Attribute:D $declared, :$shadowed!) {
    my $class := $declared.package;
    $class.^add_attribute(Attribute.new(:name<$!shadow>, :type(Int), :package($class)));
}
class ByAttribute {
    has $.first is shadowed;
    has $.second;
}
is ByAttribute.^attributes.map(*.name).sort.join(' '), '$!first $!second $!shadow',
    'the trait of an attribute may add one';
is ByAttribute.new(first => 1, second => 2).second, 2, 'the attributes after it are kept';

