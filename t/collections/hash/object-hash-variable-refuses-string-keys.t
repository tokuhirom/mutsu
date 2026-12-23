use Test;

# The keys of a plain Hash are strings, whatever they were built from, and an
# object-hash variable checks them as such (#23382).

plan 26;

sub refusal(&code) { try code(); $! ?? $!.message !! 'nothing' }
constant $str-key = q[Type check failed in binding to parameter 'key'; expected Int but got Str ("1")];

my %plain = 1 => 2;
is refusal({ my %h{Int} = {1 => 2} }), $str-key, 'a hash composer';
is refusal({ my %h{Int} = %(1 => 2) }), $str-key, '%( )';
is refusal({ my %h{Int} = %plain }), $str-key, 'a hash variable';
is refusal({ my %h{Int} = Map.new((1 => 2)) }), $str-key, 'a Map';
is refusal({ my %h{Int} = (1 => 2).Hash }), $str-key, '.Hash';
is refusal({ my %h{Int} = %(1 => 2), 3 => 4 }), $str-key, 'a hash in a list';
is refusal({ my %h{Int} = %plain.pairs }), $str-key, 'the pairs of a hash';
is refusal({ my %h{Int} = "1", 2 }), $str-key, 'a string key';
is refusal({ my %h{Int}; %h = {1 => 2} }), $str-key, 'a later assignment';
is refusal({ my Int %h{Int} = {1 => 2} }), $str-key, 'typed elements';
is refusal({ state %h{Int} = {1 => 2} }), $str-key, 'state';
{
    my %typed{Int} = 1 => 2;
    my %copy = %typed;
    is refusal({ my %h{Int} = %copy }), $str-key, 'a plain copy of an object hash';
    my %h{Int} = %typed;
    is %h.raku, '(my Any %{Int} = 1 => 2)', 'an object hash keeps its keys';
    my %p{Int} = %typed.pairs;
    is %p.raku, '(my Any %{Int} = 1 => 2)', 'so do its pairs';
}
{
    my %h{Int} = 1 => 2;
    is %h.raku, '(my Any %{Int} = 1 => 2)', 'a pair';
    %h = 3, 4;
    is %h.raku, '(my Any %{Int} = 3 => 4)', 'a list';
    %h = {};
    is %h.elems, 0, 'an empty hash';
}
{
    my %h{Cool} = {1 => 2};
    is %h.raku, '(my Any %{Cool} = "1" => 2)', 'a type that takes strings';
}

# a coercion type converts the keys
{
    my %h{Str()} = 1 => 2;
    is %h.keys[0].raku, '"1"', '%h{Str()} makes strings';
    %h = 3 => 4;
    is %h.keys[0].raku, '"3"', 'on assignment too';
    my %i{Int()} = {1 => 2};
    is %i.keys[0].raku, '1', '%h{Int()} makes numbers';
}

# binding takes a hash of that key type only
is refusal({ my %h{Int} := {1 => 2} }).substr(0, 73),
    'Type check failed in binding; expected Associative[Any,Int] but got Hash.', ':= a plain hash';
is refusal({ my %h{Int}; %h := %plain }).substr(0, 73),
    'Type check failed in binding; expected Associative[Any,Int] but got Hash.', 'a later :=';
{
    my %typed{Int} = 1 => 2;
    my %h{Int} := %typed;
    %h{3} = 4;
    is %typed{3}, 4, ':= an object hash of that type';
    my %wide{Cool} := %typed;
    is %wide{1}, 2, 'or of a narrower one';
    my %free := %typed;
    %free := %plain;
    is %free<1>, 2, 'an untyped variable can be bound again';
}
