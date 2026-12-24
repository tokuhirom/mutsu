unit module BeginMultiOrder;

# A BEGIN sees the candidates written above it, and no later one.
proto kind($) is export {*}
multi kind(Int $x) { 'int' }
our $before = BEGIN kind(5);
multi kind(5) { 'five' }
our $after = BEGIN kind(5);
multi kind(Str) { 'str' }
sub begin-kinds is export { ($before, $after, kind('a'), kind(5)) }
