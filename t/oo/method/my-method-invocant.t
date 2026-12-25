use Test;

# A `my method` is a Method: it takes any named argument, and binds `self`
# also when its invocant has a name (#23876).

plan 9;

my method extra($x) { "{self}-$x-{%_.keys.sort}" }
is extra(1, 2, :foo), '1-2-foo', 'a named argument lands in %_';
is 5.&extra(3), '5-3-', 'called as .&extra';

my method named(Int $s: $x) { "$s-{self}-$x" }
is 5.&named(3), '5-5-3', 'self with a named invocant';
my $bad = 'a';
throws-like { named($bad, 3) }, X::TypeCheck::Binding::Parameter, 'the type of the invocant is checked';

my method raw(\s: $x) { s + self + $x }
is 5.&raw(3), 13, 'self with a sigilless invocant';

my method dollar-self($self:) { ($self, self) }
is-deeply dollar-self(3), (3, 3), 'an invocant named $self';

my submethod sub-method($x, |c) { c.hash.keys.sort.join(',') }
is sub-method(1, 2, :a, :b), 'a,b', 'a capture takes the named arguments';

is &extra.^name, 'Method', 'its type';
is &named.signature.gist, '(Int $s:: $x, *%_)', 'its signature';
