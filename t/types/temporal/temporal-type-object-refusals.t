use Test;

# Methods of Instant and Duration on their type objects (#23740).

plan 7;

for Instant => <to-posix tai to-nanos>, Duration => ("to-nanos",) -> (:key($name), :value(@methods)) {
    for @methods -> $method {
        throws-like { ::($name)."$method"() }, Exception,
            message => /"Cannot look up attributes in a $name type object"/, "$name.$method";
    }
}
throws-like { Instant.Date }, X::Parameter::InvalidConcreteness, 'Instant.Date';
throws-like { Duration.tai }, X::Parameter::InvalidConcreteness, 'Duration.tai';
is Duration.new(5).tai, 5, 'an instance answers';
