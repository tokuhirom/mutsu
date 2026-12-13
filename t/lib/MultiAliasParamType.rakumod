unit module MultiAliasParamType;

# The shape of upstream NativeCall: a type re-exported through a `constant`
# alias, and exported multi candidates whose parameters name the alias.
class Types::Thing { has $.v }

my constant Thing is export(:DEFAULT, :types) = Types::Thing;

multi sub probe(Thing:D $x) is export { 'thing ' ~ $x.v }
multi sub probe(Int:D $x) is export { 'int' }
multi sub probe($x) is export { 'other' }

sub take(Thing $x) is export { 'take ok' }
