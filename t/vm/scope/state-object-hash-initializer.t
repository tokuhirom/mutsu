use Test;

# `state %h{K} = ...` is an object hash, as `my %h{K} = ...` is: its
# initializer is keyed by the key objects' `.WHICH` and the key type stays on
# the hash (Getopt::Long's `state %converter-for-type{Any:U} = (Pair.new(Int,
# ...), ...)` looked up by a type object).

plan 6;

sub lookup(Any:U $t) {
    state %c{Any:U} = (Pair.new(Int, 'int'), Pair.new(Str, 'str'));
    %c{$t}
}
is lookup(Str), 'str', 'a state object hash initializer is keyed by type object';
is lookup(Int), 'int', '... for every entry';
is lookup(Str), 'str', '... and keeps it on a later call';

sub key-type { state %c{Any:U}; %c.keyof.raku }
is key-type(), 'Any:U', 'an uninitialized state object hash keeps its key type';

sub assigned { state %c{Any:U}; %c{Int} = 1; %c.keys[0].raku }
is assigned(), 'Int', 'an element assigned later is keyed by the object';

sub counts(Any:U $t) { state %n{Any:U}; ++%n{$t} }
counts(Int); counts(Str);
is counts(Int), 2, 'the state object hash persists across calls';
