use Test;

# A `my sub` of a method body is lexical to it, also when a closure of the
# body that calls it outlives the call (ADR-23781).

plan 6;

my sub v { 'outer' }

class A {
    has $.x = 'attribute';
    method closure { my sub v { 'inner' }; -> { v() } }
    method reads-parameter($p) { my sub v { "inner $p" }; -> { v() } }
    method reads-attribute { my sub v { $!x }; -> { v() } }
}

my $closure = A.closure;
is v(), 'outer', 'the outer sub is called after the method';
is $closure(), 'inner', 'the closure calls the sub of the method';

my @closures = A.reads-parameter(1), A.reads-parameter(2);
is @closures.map({ $_() }).join(','), 'inner 1,inner 2', 'one sub for each call of the method';
is v(), 'outer', 'the outer sub is still the outer one';

is A.new.reads-attribute.(), 'attribute', 'an attribute read in the sub';
is v(), 'outer', 'and after that';
