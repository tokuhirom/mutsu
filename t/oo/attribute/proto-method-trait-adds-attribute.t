use Test;

# What a trait on a `proto method` adds to the class stays in the class.
plan 4;

my @seen;
multi sub trait_mod:<is>(Method:D $m, :$guarded!) {
    my $package := $m.package;
    @seen.push: $package.^attributes.elems;
    unless $package.^attributes.first(*.name eq '$!lock') {
        $package.^add_attribute: Attribute.new(:name<$!lock>, :type(Lock), :$package);
    }
}

class Protos {
    proto method pick(|) is guarded {*}
    multi method pick(Int) { 1 }
    multi method pick(Str) { 2 }
    method other is guarded { 3 }
}
is @seen.join(','), '0,1', 'the second trait sees the attribute of the first';
is Protos.^attributes.map(*.name).join(','), '$!lock', 'the class has it once';
is Protos.new.pick(1) + Protos.new.pick('a'), 3, 'the candidates work';
is Protos.new.other, 3, 'the other method works';
