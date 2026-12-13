use Test;

# A `state` object hash keeps its key objects from the initializer, as a `my`
# one does (#21590, Getopt::Long's `state %converter-for-type{Any:U} = ...`).

plan 8;

state %d{Any} = (Pair.new(Int, 1), Pair.new(Str, 2));
is %d{Str}, 2, 'a type-object key is found';
is %d{Int}, 1, 'and the other one';
is-deeply %d.keys.map(*.^name).sort.List, <Int Str>, 'the keys are the type objects';

state Int %e{Str} = (a => 1, b => 2);
is %e<b>, 2, 'a value-typed object hash with a Str key type';
throws-like { %e<c> = 'x' }, X::TypeCheck, 'the value type still applies';

sub lookup($t) {
    state %c{Any:U} = (Pair.new(Int, 'int'), Pair.new(Str, 'str'), Pair.new(Any, 'any'));
    %c{$t}
}
is lookup(Str), 'str', 'a routine-level state object hash, first call';
is lookup(Int), 'int', 'and a later call';

state %plain = (a => 1);
is-deeply %plain, {a => 1}, 'a plain state hash is unchanged';
