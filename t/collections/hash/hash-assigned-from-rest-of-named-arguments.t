use Test;

# A slurpy `*%v` has no containers for its values; a hash it is assigned to has
# (#25394).

plan 21;

my %outer;
class Store {
    has %!own;
    has %.public;
    has Int %!typed;
    method increment(*%v)  { %!own = %v; $_++ for %!own.values; %!own }
    method element(*%v)    { %!own = %v; %!own.values[0]++; %!own }
    method kv(*%v)         { %!own = %v; for %!own.kv -> $k, $v is rw { $v++ }; %!own }
    method pairs(*%v)      { %!own = %v; .value++ for %!own.pairs; %!own }
    method public-too(*%v) { %!public = %v; $_++ for %!public.values; %!public }
    method typed(*%v)      { %!typed = %v; $_++ for %!typed.values; %!typed.pairs.Hash }
    method capture(|c)     { %!own = c.hash; $_++ for %!own.values; %!own }
    method from-map(*%v)   { %!own = %v.Map; $_++ for %!own.values; %!own }
    method later(*%v)      { %!own = %v; self!bump; %!own }
    method !bump()         { $_ = 5 for %!own.values }
    method source(*%v)     { %!own = %v; $_++ for %!own.values; %v }
}
for <increment element kv pairs public-too typed capture from-map> -> $name {
    is-deeply Store.new."$name"(:a(1)), %(a => 2), "an attribute: $name";
}
is-deeply Store.new.increment(:a(1)), %(a => 2), "an attribute, method called by its name";
is-deeply Store.new.later(:a(1)), %(a => 5), "an attribute, written by a later method";
is-deeply Store.new.source(:a(1)), %(a => 1), "the slurpy itself keeps its value";
my $argument = 1;
is-deeply Store.new.increment(:a($argument)), %(a => 2), "an attribute, from a variable";
is $argument, 1, "... which keeps its value";

sub mine(*%v)  { my %h = %v; $_++ for %h.values; %h }
sub ours(*%v)  { our %h = %v; $_++ for %h.values; %h }
sub state(*%v) { state %h = %v; $_++ for %h.values; %h }
sub outer(*%v) { %outer = %v; $_++ for %outer.values; %outer }
is-deeply mine(:a(1)), %(a => 2), "my";
is-deeply ours(:a(1)), %(a => 2), "our";
is-deeply state(:a(1)), %(a => 2), "state";
is-deeply state(:a(7)), %(a => 3), "... which goes on from its own value";
is-deeply outer(:a(1)), %(a => 2), "a variable of an outer scope";
is-deeply ours(:a($argument)), %(a => 2), "our, from a variable";
is-deeply state(:a($argument)), %(a => 4), "state, from a variable";
is $argument, 1, "... which keeps its value";
